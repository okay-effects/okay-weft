package weft.graph

class ExactSuite extends munit.FunSuite:
  private val reg = Exact.standard

  test("the registry names the subsystems, each with a language") {
    assertEquals(reg.names, Vector("calc", "net", "rules", "prog"))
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

  test("the answer kind: a word cannot come from a number node, a number not from a choice") {
    def plan(answer: String): Plan = PlanJson.parse(
      s"""{"nodes":[{"id":"n1","kind":"derive","how":"calc","deps":[],"schema":"number","goal":"1 + 1"},
         |{"id":"ans","kind":"answer","how":"pick","deps":["n1"],"schema":$answer,"goal":""}]}""".stripMargin)
      .fold(e => fail(e), identity)
    assertEquals(Planning.answerKind(plan("\"number\""), "num"), Nil)
    assertEquals(Planning.answerKind(plan("\"text\""), "str"), Nil)
    assert(Planning.answerKind(plan("\"number\""), "str").nonEmpty)
    assert(Planning.answerKind(plan("\"choice:yes,no\""), "num").nonEmpty)
    assertEquals(Planning.answerKind(plan("\"number\""), ""), Nil)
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

  test("the planner's prompt asks for few, self-sufficient nodes and a vote of independent routes") {
    val s = Planning.system
    assert(s.contains(s"at most ${Planning.maxNodes} nodes"), "the cap is in the prompt")
    assert(s.contains("SELF-SUFFICIENT"), "a goal carries its own numbers")
    assert(s.contains("two independent routes"), "a hard quantity is voted")
    assert(s.contains("a vote needs at least two routes"), "a vote is no vote over one")
    assertEquals(Planning.limits.maxNodes, Some(Planning.maxNodes), "the cap is a plan rule too")
  }

  private def calc(src: String, in: (String, Datum)*) =
    reg.run(Request("calc", src, in.toMap)).map(a => Datum.show(a.value))

  test("calc is exact: fractions stay fractions, a decimal only when a step must be one") {
    assertEquals(calc("1/3 + 1/6"), Right("1/2"))
    assertEquals(calc("0.1 + 0.2"), Right("3/10"))
    assertEquals(calc("sqrt(16) * 2"), Right("8"))
    assertEquals(calc("2^100"), Right("1267650600228229401496703205376"))
    assert(calc("sqrt(2)").exists(_.startsWith("1.41421356")))
    assert(calc("sin(30°)").exists(_.startsWith("0.5")))
  }

  test("calc with units: dimensions are checked, the answer in a unit asked for") {
    assertEquals(calc("5[V] / 100[ohm] in mA"), Right("50"))
    assertEquals(calc("$v * 2 in km/h", "v" -> Datum.Str("10 m/s")), Right("72"))
    assert(calc("5[V] + 2[A]").left.exists(_.message.contains("adds")))
    assert(calc("5[V] in A").isLeft)
  }

  test("calc inverts an equation for its one unknown") {
    assertEquals(calc("$total = $price * x + 5", "total" -> Datum.Int(35), "price" -> Datum.Int(6)), Right("5"))
    assert(reg.check("calc", "x + y = 3", Set.empty).isLeft)
    assert(reg.check("calc", "$a + 1", Set.empty).isLeft)
    assert(reg.check("calc", "$a + 1", Set("a")).isRight)
  }

  test("the engine answers a calc node through the Exact effect: a handler around it sees every call") {
    import okay.scala3.*
    type App[X] = (Exec + Write + Exact + Store + Planner)[X]
    type WESP[X] = (Write + Exact + Store + Planner)[X]
    type ESP[X] = (Exact + Store + Planner)[X]
    type SP[X] = (Store + Planner)[X]
    type P[X] = Planner[X]
    val seen = scala.collection.mutable.Buffer.empty[String]
    val counting = new Subsystem:
      def language = CalcSystem.language
      def check(s: String, in: Set[String]) = CalcSystem.check(s, in)
      def run(r: Request) = { seen += r.source; CalcSystem.run(r) }
    val noExec: Exec.Host = jobs => jobs.map { j =>
      assert(!j.node.how.isInstanceOf[How.Tool], "calc must not reach Exec")
      Result(j.node.id, Status.Proved, j.inputs.values.head.value, Nil, 0, "picked") }
    val n = (i: String, how: How, deps: List[String], goal: String) =>
      Node(Id(i), Kind.Derive, goal, deps.map(Id(_)), Schema.Number(""), 0, how)
    val plan = Plan(Vector(n("a", How.Tool("calc"), Nil, "6 * 7"), n("b", How.Tool("calc"), List("a"), "$a + 0.5"),
      Node(Id("ans"), Kind.Answer, "", List(Id("b")), Schema.Number(""), 0, How.Code("pick"))))
    val st = new Store.Memory
    val out = Run.under(noExec, st, registry = Exact.Registry(Vector(counting)))(Engine.run[App](plan, Limits(minLevels = 1)))
    assertEquals(out.answer.map(_.value), Some(Value.Num(42.5)))
    assertEquals(seen.toList, List("6 * 7", "$a + 0.5"))
  }

  test("a prog node: the engine asks for a source (Write), runs it (Exact), tells the refusal back, and takes the value") {
    import okay.scala3.*
    type App[X] = (Exec + Write + Exact + Store + Planner)[X]
    type WESP[X] = (Write + Exact + Store + Planner)[X]
    type ESP[X] = (Exact + Store + Planner)[X]
    type SP[X] = (Store + Planner)[X]
    type P[X] = Planner[X]
    val asked = scala.collection.mutable.Buffer.empty[Write.Request]
    // the first source does not parse, the second is right
    val writer: Write.Host = rs => rs.map { r =>
      asked += r
      if r.history.isEmpty then Write.Reply("```python\nanswer = (\n```", 10) else Write.Reply("```python\nanswer = 6 * 7\n```", 12) }
    val noExec: Exec.Host = jobs => jobs.map(j => Result(j.node.id, Status.Proved, j.inputs.values.head.value, Nil, 0, "picked"))
    val plan = Plan(Vector(
      Node(Id("p"), Kind.Derive, "six times seven", Nil, Schema.Number(""), 0, How.Tool("prog")),
      Node(Id("ans"), Kind.Answer, "", List(Id("p")), Schema.Number(""), 0, How.Code("pick"))))
    val st = new Store.Memory
    val out = Run.under(noExec, st, writer = writer)(Engine.run[App](plan, Limits(minLevels = 1)))
    assertEquals(out.answer.map(_.value), Some(Value.Num(42.0)))
    assertEquals(asked.size, 2)
    assert(asked(1).history.contains("was refused"), asked(1).history)
    assertEquals(asked.head.lang, "prog")  // the writer names its language: the endpoint may decode under its grammar
    assertEquals(out.results(Id("p")).tokens, 22)
  }

  test("a value crosses nodes without rounding: fractions and big integers stay exact") {
    import okay.scala3.*
    type App[X] = (Exec + Write + Exact + Store + Planner)[X]
    type WESP[X] = (Write + Exact + Store + Planner)[X]
    type ESP[X] = (Exact + Store + Planner)[X]
    type SP[X] = (Store + Planner)[X]
    type P[X] = Planner[X]
    val noExec: Exec.Host = jobs => jobs.map(j => Result(j.node.id, Status.Proved, j.inputs.values.head.value, Nil, 0, "picked"))
    def go(goals: (String, String, List[String])*): Outcome =
      val ns = goals.map((i, g, ds) => Node(Id(i), Kind.Derive, g, ds.map(Id(_)), Schema.Number(""), 0, How.Tool("calc")))
      val last = goals.last._1
      val plan = Plan(ns.toVector :+ Node(Id("ans"), Kind.Answer, "", List(Id(last)), Schema.Number(""), 0, How.Code("pick")))
      val st = new Store.Memory
      Run.under(noExec, st)(Engine.run[App](plan, Limits(minLevels = 1)))
    // 0.1 + 0.2 - 0.3 is exactly 0 (doubles give 5.5e-17)
    assertEquals(go(("a", "0.1 + 0.2", Nil), ("b", "$a - 0.3", List("a"))).answer.map(_.value), Some(Value.Num(0.0)))
    assertEquals(go(("a", "1/3", Nil), ("b", "$a * 3", List("a"))).answer.map(_.value), Some(Value.Num(1.0)))
    // 2^100 + 1 is not a double
    assertEquals(go(("a", "2^100", Nil), ("b", "$a + 1", List("a"))).answer.map(_.value),
      Some(Value.Rat(BigInt(2).pow(100) + 1, 1)))
    assertEquals(go(("a", "1/3", Nil), ("b", "$a + 1/6", List("a"))).answer.map(_.value), Some(Value.Num(0.5)))
    assertEquals(Value.text(Value.Rat(1, 3)), "0.333333333333333")
  }

  test("net: IPv4 arithmetic, exact") {
    def net(s: String, in: (String, Datum)*) = reg.run(Request("net", s, in.toMap)).map(a => Datum.show(a.value))
    assertEquals(net("broadcast(10.253.49.106/23)"), Right("10.253.49.255"))
    assertEquals(net("broadcast(10.254.210.216/26)"), Right("10.254.210.255"))
    assertEquals(net("broadcast(10.86.77.234/22)"), Right("10.86.79.255"))
    assertEquals(net("network(10.86.77.234/22)"), Right("10.86.76.0"))
    assertEquals(net("netmask(/26)"), Right("255.255.255.192"))
    assertEquals(net("hosts(192.168.1.0/24)"), Right("254"))
    assertEquals(net("first(192.168.1.77/24)"), Right("192.168.1.1"))
    assertEquals(net("last(192.168.1.77/24)"), Right("192.168.1.254"))
    assertEquals(net("prefix(255.255.240.0)"), Right("20"))
    assertEquals(net("contains(10.0.0.0/8, 10.200.1.1)"), Right("1"))
    assertEquals(net("subnets(10.0.0.0/16, 20)"), Right("16"))
    assertEquals(net("broadcast($h)", "h" -> Datum.Str("172.16.5.9/20")), Right("172.16.15.255"))
    assert(net("broadcast(300.1.1.1/8)").isLeft)
    assert(reg.check("net", "hosts($a)", Set.empty).isLeft)
    assert(reg.check("net", "hosts($a)", Set("a")).isRight)
  }

  test("rules: facts and rules, a question, solved exactly") {
    def rules(s: String) = reg.run(Request("rules", s, Map.empty)).map(a => Datum.show(a.value))
    val fam = "parent(tom, bob).\nparent(bob, ann).\nancestor(X, Y) :- parent(X, Y).\nancestor(X, Z) :- parent(X, Y), ancestor(Y, Z).\n"
    assertEquals(rules(fam + "?- ancestor(tom, X)."), Right("[bob, ann]"))
    assertEquals(rules(fam + "?# ancestor(X, Y)."), Right("3"))
    assertEquals(rules(fam + "?- ancestor(ann, tom)."), Right("False"))
    assertEquals(rules("seat(a). seat(b). seat(c).\nleft(a, b).\nfree(X) :- seat(X), not left(X, b), X != b.\n?- free(X)."),
      Right("c"))
    assert(rules("parent(tom bob).\n?- parent(X, Y).").isLeft)
    assert(rules("parent(tom, bob).").left.exists(_.message.contains("last line")))
    assert(reg.check("rules", fam + "?- ancestor(tom, X).", Set.empty).isRight)
  }

  test("a plan survives being stored and read back (the plan phase and the run phase)") {
    val p = Plan(Vector(
      Node(Id("a"), Kind.Derive, "6 * 7", Nil, Schema.Number("m"), 0, How.Tool("calc")),
      Node(Id("b"), Kind.Derive, "the broadcast address of 10.1.2.3/24", Nil, Schema.Text, 800, How.Tool("net")),
      Node(Id("ans"), Kind.Answer, "", List(Id("a")), Schema.Number("m"), 0, How.Code("pick"))))
    assertEquals(PlanJson.parse(Render.plan(p).render), Right(p))
  }
