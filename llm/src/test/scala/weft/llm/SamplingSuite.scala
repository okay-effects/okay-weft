package weft.llm

import okay.llm.Sampling

/** okay-llm's sampling fields as Weft's (no model needed) */
class SamplingSuite extends munit.FunSuite:
  test("the penalties cross to Weft's sampling; a missing field is the default") {
    val s = WeftBackend.sampling(Sampling(temperature = Some(0.6), topK = Some(20), topP = Some(0.95),
      seed = Some(7), presencePenalty = Some(1.5), frequencyPenalty = Some(0.5)))
    assertEquals((s.temperature, s.topK, s.topP, s.seed), (0.6f, 20, 0.95f, 7))
    assertEquals((s.presencePenalty, s.frequencyPenalty), (1.5f, 0.5f))
    val d = WeftBackend.sampling(Sampling())
    assertEquals((d.temperature, d.presencePenalty, d.frequencyPenalty), (0f, 0f, 0f))
  }
