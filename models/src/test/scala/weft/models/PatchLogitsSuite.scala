package weft.models

import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** a patch's changes to the logits, against the formulas, on the exact reference backend */
class PatchLogitsSuite extends munit.FunSuite:
  type App[X] = (Tensor + Throws % ShapeError)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  private val xs = Vector(-9f, -2f, -0.5f, 0f, 0.5f, 2f, 9f, 30f)

  private def apply(patch: String): Vector[Float] =
    val p = Patch.parse(Json.fromText(patch))
    run(Throws.run(Tensor.handler[App, Failing, Vector[Float]](ReferenceBackend())(
      for
        x <- Tensor.const[App](Shape(1, 1, xs.length), xs*)
        y <- Patch.logits[App](p, x)
        out <- Tensor.read[App](y)
      yield out))) match
      case Right(v) => v
      case Left(e) => fail(e.message)

  private def near(a: Vector[Float], b: Vector[Float], eps: Float = 1e-4f): Unit =
    assertEquals(a.length, b.length)
    a.zip(b).foreach((x, y) => assert(math.abs(x - y) <= eps, s"$a vs $b"))

  test("scale multiplies") { near(apply("""{"logit_scale":0.5}"""), xs.map(_ * 0.5f)) }

  test("the soft cap is c·tanh(x/c): bounded by c, near x where x is small") {
    val got = apply("""{"logit_softcap":5}""")
    near(got, xs.map(x => (5.0 * math.tanh(x / 5.0)).toFloat), 1e-3f)
    assert(got.forall(math.abs(_) <= 5f))
  }

  test("scale, then the soft cap, then the bias") {
    val got = apply("""{"logit_scale":2,"logit_softcap":10,"token_bias":{"1":-3,"7":1.5}}""")
    val want = xs.zipWithIndex.map((x, i) => (10.0 * math.tanh(2.0 * x / 10.0)).toFloat + (if i == 1 then -3f else if i == 7 then 1.5f else 0f))
    near(got, want, 1e-3f)
  }

  test("a bias on a token outside the vocabulary is ignored; a bad key or cap is refused") {
    near(apply("""{"token_bias":{"500":9}}"""), xs)
    intercept[IllegalArgumentException](Patch.parse(Json.fromText("""{"token_bias":{"cat":1}}""")))
    intercept[IllegalArgumentException](Patch.parse(Json.fromText("""{"logit_softcap":0}""")))
  }

  test("many biased tokens (a constant row) give what a few (updates) give") {
    val many = (0 until 8).map(i => s""""$i":${i * 0.25}""").mkString("{\"token_bias\":{", ",", "}}")
    near(apply(many), xs.zipWithIndex.map((x, i) => x + i * 0.25f))
    // 20 tokens would be the constant row's route: ids past the vocabulary (8) are ignored, the rest as above
    val twenty = (0 until 20).map(i => s""""$i":${i * 0.25}""").mkString("{\"token_bias\":{", ",", "}}")
    near(apply(twenty), xs.zipWithIndex.map((x, i) => x + i * 0.25f))
  }
