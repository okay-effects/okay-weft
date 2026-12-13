package weft.models

import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** OpenAI's presence and frequency penalties on the logits, on the exact reference backend */
class PenaltySuite extends munit.FunSuite:
  type App[X] = (Tensor + Throws % ShapeError)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  private def apply(logits: Vector[Float], generated: Vector[Int], s: Sampling): Vector[Float] =
    run(Throws.run(Tensor.handler[App, Failing, Vector[Float]](ReferenceBackend())(
      for
        x <- Tensor.const[App](Shape(1, 1, logits.length), logits*)
        y <- Lm.penalized[App](x, generated.foldLeft(Map.empty[Int, Int])(Lm.counted), s)
        out <- Tensor.read[App](y)
      yield out))) match
      case Right(v) => v
      case Left(e) => fail(e.message)

  private val xs = Vector(1f, 2f, 3f, 0.5f)

  test("a token that appeared loses the presence penalty once") {
    assertEquals(apply(xs, Vector(1), Sampling(presencePenalty = 1f)), Vector(1f, 1f, 3f, 0.5f))
  }

  test("the frequency penalty is per occurrence, and the two add up") {
    assertEquals(apply(xs, Vector(2, 2), Sampling(frequencyPenalty = 0.5f)), Vector(1f, 2f, 2f, 0.5f))
    // token 0 appeared once: 1 - (1 + 0.5); token 1 twice: 2 - (1 + 2 * 0.5)
    assertEquals(apply(xs, Vector(0, 1, 1), Sampling(presencePenalty = 1f, frequencyPenalty = 0.5f)),
      Vector(-0.5f, 0f, 3f, 0.5f))
  }

  test("no penalty set, or nothing generated: the logits as they are") {
    assertEquals(apply(xs, Vector(1, 1), Sampling()), xs)
    assertEquals(apply(xs, Vector.empty, Sampling(presencePenalty = 2f)), xs)
  }

  test("an id outside the vocabulary is ignored") {
    assertEquals(apply(xs, Vector(9), Sampling(presencePenalty = 1f)), xs)
  }

  test("the counts are kept as tokens come, as many as the whole history holds") {
    val history = Vector(2, 2, 0, 2, 5, 0)
    assertEquals(history.foldLeft(Map.empty[Int, Int])(Lm.counted),
      history.groupBy(identity).view.mapValues(_.size).toMap)
  }
