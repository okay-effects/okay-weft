package weft.graph.loop

class ModellerSuite extends munit.FunSuite:
  private val prose = "A table has 7 slots. Insert keys 10, 17, 3 with h(k) = k mod 7 and linear probing step 1. Which slot holds 3?"
  private val ask = Ask("slot of 3", AskKind.Index(0))
  private def good = ModelJson.encode(Hashing(7, List(10, 17, 3), ProbeRule.Linear(1), 7, ask)).render
  private def wrong = ModelJson.encode(Hashing(7, List(10, 17), ProbeRule.Linear(1), 7, ask)).render   // drops key 3

  test("a good model is built at the first try"):
    Modeller.build(prose, (_, _, _) => good) match
      case Modeller.Outcome.Built(_: Hashing, ts) => assertEquals(ts.size, 1)
      case o => fail(s"$o")

  test("a refuted model is told back with its error and analysis, and the second try is built"):
    var seen = List.empty[String]
    val out = Modeller.build(prose, (_, _, h) => { seen = seen :+ h; if h.isEmpty then wrong else good })
    assert(out.isInstanceOf[Modeller.Outcome.Built])
    assertEquals(out.tries.size, 2)
    assert(seen(1).contains("was refuted") && seen(1).contains("Analysis:") && seen(1).contains("3"), seen(1))
    assert(seen(1).indexOf("refuted") < seen(1).indexOf("Analysis"))   // the analysis follows the error

  test("three refutations make the model unreadable, with every try kept"):
    val out = Modeller.build(prose, (_, _, _) => wrong)
    assert(out.isInstanceOf[Modeller.Outcome.Unreadable])
    assertEquals(out.tries.size, 3)

  test("a text that is no model is an error in words"):
    val t = Modeller.attempt("I think it is 3", prose)
    assert(!t.ok && t.errors.head.contains("Unreadable"))
