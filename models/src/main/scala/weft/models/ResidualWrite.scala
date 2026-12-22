package weft.models

import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** WRITE INTO THE RESIDUAL STREAM (specs/organs.md §6): after application `layer`, `vector` times `strength` is added
 * to the hidden state of every position that layer computes. With `refRms` the addition is also times that position's
 * own root mean square over `refRms` (§5): a vector made where the stream had that size keeps its share of the stream
 * where another write has made it bigger. That factor is at most `maxScale`: a position whose stream is hundreds of
 * times the usual (the first one, an attention sink) would otherwise get hundreds of times the write, and the model
 * says nothing sensible after it. A WRITE IS DATA: what is not written is not in the program, so a refused
 * write leaves the states equal to no write, bit for bit. */
final case class ResidualWrite(layer: Int, vector: Vector[Float], strength: Float = 1f, refRms: Option[Float] = None,
    maxScale: Float = 4f)

object ResidualWrite:
  /** what a policy said of a write */
  final case class Entry(write: ResidualWrite, refused: Option[String])

  /** THE POLICY DECIDES: the writes it lets through, and a journal of every one asked. A model may ask; it does not
   * decide */
  def admit(asked: Vector[ResidualWrite],
      policy: ResidualWrite => Option[String]): (Vector[ResidualWrite], Vector[Entry]) =
    val journal = asked.map(w => Entry(w, policy(w)))
    (journal.collect { case Entry(w, None) => w }, journal)

  /** the writes of a layer added to its output `h` [1, rows, hidden]. Every write measures the stream as the layer
   * left it, so the order of writes does not change the sum's scales */
  def apply[R[_]](h: T, writes: Vector[ResidualWrite], eps: Float)(using
      In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    if writes.isEmpty then pure(h)
    else
      val hidden = h.shape.dims(2).value.get.toInt
      val rows = h.shape.dims(1).value.get.toInt
      def one(acc: T, w: ResidualWrite): T ! R =
        if w.vector.length != hidden then
          Throws.raise[ShapeError, R](ShapeError(s"a write of ${w.vector.length} numbers into a stream of $hidden"))
        else
          for
            v0 <- Tensor.const[R](Shape(1, 1, hidden), w.vector.map(_ * w.strength)*)
            v1 <- w.refRms match
              // one row a position (add does not broadcast, mul does)
              case None =>
                Tensor.const[R](Shape(1, rows, 1), Vector.fill(rows)(1f)*).flatMap(Tensor.mul[R](v0, _))
              case Some(ref) =>
                // rms(h) = sum(h * h/rms(h)) / hidden, a row
                for
                  ones <- Tensor.const[R](Shape(hidden), Vector.fill(hidden)(1f)*)
                  x <- Tensor.cast[R](h, v0.ty.dtype)
                  unit <- Tensor.rmsNorm[R](x, ones, eps)
                  xu <- Tensor.mul[R](x, unit)
                  s <- Tensor.sum[R](xu, 2, keep = true)
                  k <- Tensor.scale[R](s, 1f / (hidden * ref))
                  cap <- Tensor.const[R](Shape(1, rows, 1), Vector.fill(rows)(w.maxScale)*)
                  // min(k, cap) = cap - relu(cap - k)
                  over <- Tensor.scale[R](k, -1f).flatMap(Tensor.add[R](cap, _)).flatMap(Tensor.relu[R](_))
                  capped <- Tensor.scale[R](over, -1f).flatMap(Tensor.add[R](cap, _))
                  scaled <- Tensor.mul[R](v0, capped)
                yield scaled
            v <- Tensor.cast[R](v1, acc.ty.dtype)
            out <- Tensor.add[R](acc, v)
          yield out
      writes.foldLeft(pure(h): T ! R)((acc, w) => acc.flatMap(one(_, w)))

  /** `okay_patch`'s `writes`: [{"layer": 12, "vector": [..], "strength": 2.0, "ref_rms": 0.9}] */
  def parse(j: Json): Vector[ResidualWrite] =
    j.field("writes").fold(Vector.empty[ResidualWrite])(_.list.map(w =>
      ResidualWrite(w("layer").int, w("vector").list.map(_.double.toFloat).toVector,
        w.field("strength").fold(1f)(_.double.toFloat), w.field("ref_rms").map(_.double.toFloat),
        w.field("max_scale").fold(4f)(_.double.toFloat))).toVector)
