package weft

import okay.scala3.*
import okay.scala3.std.*
import Tensor.*

class TensorSuite extends munit.FunSuite:
  type App[X] = (Tensor + Throws % ShapeError)[X]
  type Traced[X] = (Tensor + Throws % ShapeError + Writer % String)[X]

  def runRef[A](p: A ! App, dims: Map[String, Long] = Map.empty): Either[ShapeError, A] =
    run(Throws.run(Tensor.reference(dims)(p)))

  def near(a: Vector[Float], b: Vector[Float], eps: Float = 1e-5f): Unit =
    assertEquals(a.length, b.length)
    a.zip(b).foreach((x, y) => assert(math.abs(x - y) <= eps, s"$x vs $y in $a / $b"))

  test("matmul of two matrices, by hand"):
    def p: Vector[Float] ! App =
      for
        a <- const[App](Shape(2, 3), 1, 2, 3, 4, 5, 6)
        b <- const[App](Shape(3, 2), 7, 8, 9, 10, 11, 12)
        c <- matmul[App](a, b)
        d <- read[App](c)
      yield d
    assertEquals(runRef(p), Right(Vector(58f, 64f, 139f, 154f)))

  test("softmax rows sum to one; rmsnorm and silu agree with their formulas"):
    def p: (Vector[Float], Vector[Float], Vector[Float]) ! App =
      for
        x <- const[App](Shape(2, 2), 0, 0, 1, 3)
        w <- const[App](Shape(2), 1, 2)
        s <- softmax[App](x)
        n <- rmsNorm[App](x, w, 0f)
        u <- silu[App](x)
        sv <- read[App](s)
        nv <- read[App](n)
        uv <- read[App](u)
      yield (sv, nv, uv)
    val Right((sv, nv, uv)) = runRef(p): @unchecked
    near(sv.take(2), Vector(0.5f, 0.5f))
    near(sv.drop(2), Vector(0.11920292f, 0.8807971f))
    near(nv.drop(2), Vector(1f / math.sqrt(5.0).toFloat, 6f / math.sqrt(5.0).toFloat))
    near(uv.drop(2), Vector(0.7310586f, 3f * 0.95257413f))

  test("a program whose shapes do not fit is refused before anything runs"):
    def p: Vector[Float] ! App =
      for
        a <- const[App](Shape(2, 3), 1, 2, 3, 4, 5, 6)
        b <- const[App](Shape(2, 3), 1, 2, 3, 4, 5, 6)
        c <- matmul[App](a, b)
        d <- read[App](c)
      yield d
    runRef(p) match
      case Left(ShapeError(m)) => assert(m.contains("matmul"), m)
      case other => fail(s"expected a shape error, got $other")

  test("shape rules work on symbolic dimensions: S x D . D x V is S x V, S + 1 is not S"):
    val (s, d, v) = (Dim.named("S"), Dim.named("D"), Dim.named("V"))
    def t(id: Int, sh: Shape) = T(id, Ty(DType.F32, sh))
    assertEquals(Expr.infer(Expr.MatMul(t(0, Shape(s, d)), t(1, Shape(d, v)))), Right(Ty(DType.F32, Shape(s, v))))
    assert(Expr.infer(Expr.MatMul(t(0, Shape(s + 1, d)), t(1, Shape(s, v)))).isLeft)
    assert(Expr.infer(Expr.Add(t(0, Shape(s, d)), t(1, Shape(d, s)))).isLeft)

  test("lazy: the reference handler computes only what a read needs, once"):
    def p: Vector[Float] ! App =
      for
        a <- const[App](Shape(2, 2), 1, 2, 3, 4)
        b <- add[App](a, a)
        c <- mul[App](b, b)
        _ <- add[App](c, c)              // asked, never read
        v <- read[App](c)
        _ <- read[App](c)                // twice: the second is the stored value
      yield v
    val b = ReferenceBackend()
    val Right(v) = run(Throws.run(Tensor.handler[App, Throws % ShapeError, Vector[Float]](b)(p))): @unchecked
    val g = b.graph
    assertEquals(v, Vector(4f, 16f, 36f, 64f))
    assertEquals(g.size, 4)        // four nodes asked
    assertEquals(g.computed, 3)    // const, add, mul: the last add was never needed

  test("an interceptor sees every operation, the program unchanged"):
    type Rest[X] = (Throws % ShapeError + Writer % String)[X]
    def p: Vector[Float] ! Traced =
      for
        a <- const[Traced](Shape(1, 2), 1, 2)
        b <- add[Traced](a, a)
        v <- read[Traced](b)
      yield v
    val traced = observe[Tensor, Traced, Vector[Float]](p)(
      [X] => (op: Tensor[X]) => Writer.tell[String, Traced](op match
        case Tensor.Node(e, _) => e.getClass.getSimpleName
        case Tensor.Read(_) => "Read"))
    val handled = Tensor.reference[Traced, Rest, Vector[Float]]()(traced)
    val Right((log, out)) =
      run(Throws.run(Writer.run[String, Rest, Throws % ShapeError, Vector[Float]](handled))): @unchecked
    assertEquals(out, Vector(2f, 4f))
    assertEquals(log, List("Const", "Add", "Read"))
