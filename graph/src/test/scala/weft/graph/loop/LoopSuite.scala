package weft.graph.loop

class LoopSuite extends munit.FunSuite:
  private val prose = "A table has 7 slots. Insert keys 10, 17, 3 with h(k) = k mod 7 and linear probing step 1. Which slot holds the last key?"
  private val ask = Ask("slot of the last key", AskKind.Index(0))
  private def model(keys: List[Int]) = ModelJson.encode(Hashing(7, keys, ProbeRule.Linear(1), 7, ask)).render

  private def host(writer: Modeller.Writer, amends: Option[Problem] = None) = new Host:
    def writeModel = writer
    def hypothesise(p: Problem) = List(Hypothesis("h1", List("*"), "a guess", None))
    def check(h: Hypothesis, slice: Map[String, String]) = Verdict.Refuted(h.id, "no")
    def diagnose(p: Problem, v: List[Verdict]) = Analysis.Diagnose("all refuted", List("c1"))
    def amend(p: Problem, cause: String) = amends

  test("only a proved answer wanted: no model guesses when no solver takes the question"):
    val loan = """{"class":"loan","principal":"12000","rates":[{"fromMonth":1,"annualRate":0.06}],"monthlyPayment":"0",
      "oneOffs":[],"months":24,"ask":{"what":"the net present value","kind":{"t":"Count"}},"unused":[]}"""
    val prose = "I borrow 12000 at 6% a year for 24 months."
    Loop.run("p1", prose, host((_, _, _) => loan), Store.memory, proved = true) match
      case Result.Exited(why, _) => assert(why.contains("not the balance"), why)
      case other => fail(other.toString)

  test("a valid model of an exact class is answered by the solver, with every step on disk"):
    val store = Store.memory
    val r = Loop.run("r1", prose, host((_, _, _) => model(List(10, 17, 3))), store)
    assertEquals(r, Result.Answered(Val.int(5), List("h1") ++ Solve(Hashing(7, List(10, 17, 3), ProbeRule.Linear(1), 7, ask)).toOption.get.facts, 1))
    val keys = store.files.keys.toSet
    assert(Set("r1/problem.txt", "r1/cycle-1/model.json", "r1/cycle-1/validate.json", "r1/cycle-1/hypotheses/h1.json",
      "r1/cycle-1/checks/h1.json", "r1/cycle-1/analysis.json", "r1/result.json").subsetOf(keys), keys.toString)

  test("a model refuted before any hypothesis is rewritten; hopeless ones exit with the errors"):
    val store = Store.memory
    var n = 0
    val r = Loop.run("r2", prose, host((_, _, _) => { n += 1; if n == 1 then model(List(10, 17)) else model(List(10, 17, 3)) }), store)
    assert(r.isInstanceOf[Result.Answered])
    assert(store.files.contains("r2/cycle-1/writer/try-1.json") && store.files.contains("r2/cycle-1/writer/try-2.json"))
    val bad = Loop.run("r3", prose, host((_, _, _) => model(List(10, 17))), Store.memory)
    assert(bad.isInstanceOf[Result.Exited], bad.toString)

  test("a class with no solver: all refuted, no cause confirmed is an exit with the analysis"):
    val t = ModelJson.encode(Table(List(Column("n", Ty.Int)), List(List(Val.int(1)), List(Val.int(2))), Ask("the weirdness", AskKind.Count))).render
    val r = Loop.run("r4", "A table has a column n with rows 1 and 2. What is the sum?", host((_, _, _) => t), Store.memory)
    assertEquals(r, Result.Exited("all refuted (no cause confirmed)", 1))

  test("a confirmed cause amends the model and a new cycle starts; the amended model must pass validation"):
    val t = Table(List(Column("n", Ty.Int)), List(List(Val.int(1)), List(Val.int(2))), Ask("the weirdness", AskKind.Count))
    val store = Store.memory
    val fixed = t.copy(ask = Ask("another weirdness of n", AskKind.Count))
    val r = Loop.run("r5", "A table has a column n with rows 1 and 2. What is the sum?",
      host((_, _, _) => ModelJson.encode(t).render, Some(fixed)), store, maxCycles = 2)
    assertEquals(r, Result.Exited("all refuted", 2))   // the cycle limit ends it after the amendment
    assert(store.files.contains("r5/cycle-2/model.json"))
    assert(store.files("r5/cycle-2/model.json").contains("amends: r5/cycle-1/analysis.json#c1"))
