package weft.inlay

import okay.inlay.{Forward, Interpret, Program, Weights}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.Tensor.*

/** OKAY-INLAY'S WEIGHTS AS A WEFT PROGRAM (SPEC §14): a compiled program (`okay.inlay.Weights`) is matrices and the
 * layers of a transformer; here those layers are written in the Tensor effect, so they run on any Weft backend — the
 * reference (exact, no native code), MLX, a kernel added later — beside a language model on the same backend and
 * through the same effects. okay-inlay does not know Weft and Weft's core does not know okay-inlay: this module is the
 * only place that knows both. The law stays inlay's: decoded, the answer is the interpreter's. */
object WeftForward:
  type Row[X] = (Tensor + Throws % ShapeError)[X]

  private def matrix[R[_]](m: Array[Array[Float]])(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    const[R](Shape(m.length, if m.isEmpty then 0 else m(0).length), m.flatten.toIndexedSeq*)

  /** the layers over the embedded positions (the start first): the residual, one row per position */
  def layers[R[_]](w: Weights, x0: Array[Array[Float]])(using In[Tensor, R], In[Throws % ShapeError, R])
      : Vector[Float] ! R =
    val n = x0.length
    val d = w.layout.dims
    val mask = Array.tabulate(n, n)((i, j) => if w.causal && j > i then Float.NegativeInfinity else 0f)
    def head(x: T, m: T, h: okay.inlay.HeadW): T ! R =
      for
        qk <- matrix[R](h.qk)
        ov <- matrix[R](h.ovT)
        xqk <- matmul[R](x, qk)
        xt <- transpose[R](x, 1, 0)
        raw <- matmul[R](xqk, xt)
        masked <- add[R](raw, m)
        a <- softmax[R](masked)
        xov <- matmul[R](x, ov)
        out <- matmul[R](a, xov)
      yield out
    def layer(x: T, m: T, l: okay.inlay.LayerW): T ! R =
      for
        heard <- l.heads.foldLeft(zeros[R](Ty(DType.F32, Shape(n, d)))) { (acc, h) =>
          for a <- acc; o <- head(x, m, h); s <- add[R](a, o) yield s }
        x1 <- add[R](x, heard)
        x2 <- if l.mlp.w1.isEmpty then pure(x1) else
          for
            w1 <- matrix[R](l.mlp.w1T)
            w2 <- matrix[R](l.mlp.w2T)
            pre <- matmul[R](x1, w1)
            hid <- relu[R](pre)
            out <- matmul[R](hid, w2)
            sum <- add[R](x1, out)
          yield sum
      yield x2
    for
      x <- matrix[R](x0)
      m <- matrix[R](mask)
      y <- w.layers.foldLeft(pure[T, R](x))((acc, l) => acc.flatMap(layer(_, m, l)))
      out <- read[R](y)
    yield out

  /** every position's record, decoded (the start not among them), on `backend` */
  def records(p: Program, w: Weights, inputs: Vector[Interpret.Record], backend: Backend): Vector[Interpret.Record] =
    val x0 = Forward.embed(p, w, inputs)
    val d = w.layout.dims
    run(Throws.run(Tensor.handler[Row, Throws % ShapeError, Vector[Float]](backend)(layers[Row](w, x0)))) match
      case Left(e) => throw IllegalStateException(e.message)
      case Right(flat) =>
        flat.grouped(d).drop(1).map(x => p.fields.map(f => f.name -> Forward.decode(w.layout, f, x.toArray)).toMap)
          .toVector
