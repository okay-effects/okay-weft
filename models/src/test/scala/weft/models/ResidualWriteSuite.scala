package weft.models

import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** specs/organs.md §6: the laws of a write into the residual stream, on the reference backend */
class ResidualWriteSuite extends munit.FunSuite:
  type App[X] = (Tensor + Throws % ShapeError)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  private val eps = 1e-6f
  /** two positions of a stream 4 wide: rms 1 and rms 3 */
  private val stream = Vector(1f, -1f, 1f, -1f, 3f, 3f, -3f, -3f)

  private def written(writes: Vector[ResidualWrite]): Either[ShapeError, Vector[Float]] =
    run(Throws.run(Tensor.handler[App, Failing, Vector[Float]](ReferenceBackend())(for
      h <- Tensor.const[App](Shape(1, 2, 4), stream*)
      o <- ResidualWrite[App](h, writes, eps)
      r <- Tensor.read[App](o)
    yield r)))

  private def near(a: Vector[Float], b: Vector[Float]): Unit =
    assertEquals(a.length, b.length)
    a.zip(b).foreach((x, y) => assert(math.abs(x - y) <= 1e-4f, s"$x vs $y in $a"))

  private val v = Vector(1f, 0f, 0f, 2f)

  test("no write, and a refused write, leave the stream bit for bit"):
    assertEquals(written(Vector.empty), Right(stream))
    val (allowed, journal) = ResidualWrite.admit(Vector(ResidualWrite(0, v)), _ => Some("not in the allowed set"))
    assertEquals(written(allowed), Right(stream))
    assertEquals(journal.map(_.refused), Vector(Some("not in the allowed set")))

  test("a plain write adds the vector times the strength to every position"):
    val got = written(Vector(ResidualWrite(0, v, strength = 2f))).fold(e => fail(e.message), identity)
    near(got, stream.zipWithIndex.map((x, i) => x + 2f * v(i % 4)))

  test("with ref_rms each position gets the vector times its own rms over the reference"):
    val got = written(Vector(ResidualWrite(0, v, refRms = Some(2f)))).toOption.get
    val k = Vector(0.5f, 1.5f)
    near(got, stream.zipWithIndex.map((x, i) => x + k(i / 4) * v(i % 4)))

  test("the scale is at most max_scale: a position far larger than the reference does not get its size times over"):
    // rms 1 and 3 over a reference of 0.01 would be factors of 100 and 300
    val got = written(Vector(ResidualWrite(0, v, refRms = Some(0.01f), maxScale = 2f))).toOption.get
    near(got, stream.zipWithIndex.map((x, i) => x + 2f * v(i % 4)))

  test("two writes both measure the stream as the layer left it: their order does not matter"):
    val a = ResidualWrite(0, v, refRms = Some(1f))
    val b = ResidualWrite(0, Vector(0f, 5f, 0f, 0f), refRms = Some(1f))
    near(written(Vector(a, b)).toOption.get, written(Vector(b, a)).toOption.get)

  test("a vector of another width is refused"):
    assert(written(Vector(ResidualWrite(0, Vector(1f)))).isLeft)
