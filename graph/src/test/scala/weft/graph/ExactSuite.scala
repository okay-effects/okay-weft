package weft.graph

class ExactSuite extends munit.FunSuite:
  private val reg = Exact.standard

  test("the registry names the subsystems, each with a language") {
    assertEquals(reg.names, Vector("calc", "prog"))
    assertEquals(reg("calc").map(_.language.writing), Some(Writing.Direct))
  }

  test("a model node whose goal is an exact expression is made a calc node; a check stays the model's") {
    val text = """{"nodes":[{"id":"n1","kind":"derive","how":"model","deps":[],"schema":"number","goal":"2 + 3"},
      {"id":"chk","kind":"check","how":"model","deps":["n1"],"schema":"choice:yes,no","goal":"$n1 > 4"},
      {"id":"ans","kind":"answer","how":"pick","deps":["n1"],"schema":"number","goal":""}]}"""
    val plan = PlanJson.parse(text).fold(e => fail(e), identity)
    val out = Planning.promote(plan)
    assertEquals(out.nodes.head.how, How.Tool("calc"))
    assertEquals(out.nodes(1).how, How.Model("executor"))
    assertEquals(out.nodes(2).how, How.Code("pick"))
  }

  test("calc and prog answer through one interface, exactly") {
    val c = reg.run(Request("calc", "$a * 2 + 1", Map("a" -> Datum.Num(20))))
    assertEquals(c.map(a => Datum.show(a.value)), Right("41"))
    val p = reg.run(Request("prog", "answer = 2**100", Map.empty))
    assertEquals(p.map(a => Datum.show(a.value)), Right("1267650600228229401496703205376"))
    assertEquals(p.map(_.device), Right(Device.Cpu))
  }

  test("a refusal says why, and a spent budget is a refusal") {
    assert(reg.run(Request("calc", "$a +", Map("a" -> Datum.Num(1)))).isLeft)
    assert(reg.check("prog", "def (", Set.empty).left.exists(_.isInstanceOf[Refusal.Syntax]))
    val slow = reg.run(Request("prog", "while True:\n  pass", Map.empty, Budget(steps = 10_000, millis = 1000)))
    assert(slow.left.exists(_.isInstanceOf[Refusal.Budgeted]), slow.toString)
    assert(reg.run(Request("nope", "", Map.empty)).left.exists(_.isInstanceOf[Refusal.Unsupported]))
  }

  test("the planner's prompt lists exactly the registry") {
    reg.names.foreach(n => assert(Planning.system.contains("\"" + n + "\""), n))
  }
