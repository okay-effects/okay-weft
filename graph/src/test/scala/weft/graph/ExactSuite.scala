package weft.graph

class ExactSuite extends munit.FunSuite:
  private val reg = Exact.standard

  test("the registry names the subsystems, each with a language") {
    assertEquals(reg.names, Vector("calc", "prog"))
    assertEquals(reg("calc").map(_.language.writing), Some(Writing.Direct))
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
