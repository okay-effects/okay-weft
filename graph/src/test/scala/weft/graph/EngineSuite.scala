package weft.graph

import okay.scala3.*

class EngineSuite extends munit.FunSuite:
  type App[X] = (Exec + Write + Exact + Store + Planner)[X]
  type WESP[X] = (Write + Exact + Store + Planner)[X]
  type ESP[X] = (Exact + Store + Planner)[X]
  type SP[X] = (Store + Planner)[X]
  type P[X] = Planner[X]

  private def id(s: String) = Id(s)
  private def node(i: String, kind: Kind, deps: List[String] = Nil, schema: Schema = Schema.Number("units"), budget: Int = 100,
      how: How = How.Model("executor")) = Node(id(i), kind, s"goal of $i", deps.map(id), schema, budget, how)
  private def ok(n: Node, v: Double, tokens: Int = 50) = Result(n.id, Status.Proved, Value.Num(v), Nil, tokens, s"trace of ${n.id}")

  /** a plan with two ways to the same number, a merge and an answer: three levels */
  private val plan = Plan(Vector(node("b1", Kind.Derive), node("b2", Kind.Derive),
    node("m", Kind.Merge, List("b1", "b2")), node("a", Kind.Answer, List("m"), how = How.Code("pick"))))

  private def go(p: Plan, ex: Exec.Host, pl: Planner.Host = Planner.fixed, limits: Limits = Limits()): (Outcome, Store.Memory) =
    val st = new Store.Memory
    val out = Run.under(ex, st, planner = pl)(Engine.run[App](p, limits))
    (out, st)

  private def scripted(f: Job => Result): (Exec.Host, scala.collection.mutable.Buffer[Vector[Job]]) =
    val calls = scala.collection.mutable.Buffer.empty[Vector[Job]]
    (jobs => { calls += jobs; jobs.map(f) }, calls)

  test("a plan runs a level at a time: siblings together, each node sees only its dependencies") {
    val (ex, calls) = scripted(j => ok(j.node, if j.node.id.value == "m" || j.node.id.value == "a" then j.inputs.values.map(_.value).collect { case Value.Num(x) => x }.sum else 21))
    val (out, st) = go(plan, ex)
    assertEquals(calls.map(_.map(_.node.id.value)).toList, List(Vector("b1", "b2"), Vector("m"), Vector("a")))
    assertEquals(calls(1).head.inputs.keySet, Set(id("b1"), id("b2")))   // the merge sees its two, nothing else
    assertEquals(calls(2).head.inputs.keySet, Set(id("m")))
    assertEquals(out.ending, Ending.Answered)
    assertEquals(out.answer.map(_.value), Some(Value.Num(42.0)))
    assertEquals(out.spent, 200)
    assertEquals(out.rounds, 3)
    assertEquals(st.results.keys.toList.map(_.value), List("b1", "b2", "m", "a"))
    assertEquals(st.recall(id("m")), Some("trace of m"))
  }

  test("a node sees every result so far, not only its dependencies") {
    val (ex, calls) = scripted(j => ok(j.node, 1))
    val (out, _) = go(plan, ex)
    assertEquals(calls(0).map(_.known.size), Vector(0, 0))   // the first level: nothing before it
    assertEquals(calls(1).head.known.map(_.id.value), Vector("b1", "b2"))   // the merge sees its siblings too
    assertEquals(calls(2).head.known.map(_.id.value), Vector("b1", "b2", "m"))
    assertEquals(out.ending, Ending.Answered)
  }

  test("a result that does not fit its schema is retried, then Failed, and what rests on it does not run") {
    var tries = 0
    val (ex, calls) = scripted { j =>
      if j.node.id.value == "b1" then { tries += 1; if j.attempt == 0 then Result(j.node.id, Status.Proved, Value.Str("about 40"), Nil, 10, "") else ok(j.node, 40) }
      else ok(j.node, 2) }
    val (out, _) = go(plan, ex)
    assertEquals(tries, 2)
    assertEquals(out.results(id("b1")).value, Value.Num(40.0))
    assertEquals(out.ending, Ending.Answered)
    val (none, _) = go(plan, scripted(j => Result(j.node.id, Status.Proved, Value.Str("no"), Nil, 1, ""))._1, limits = Limits(retries = 0))
    assertEquals(none.results(id("b1")).status, Status.Failed)
    assertEquals(none.results(id("m")).status, Status.Failed)   // its dependencies failed
    assertEquals(none.results(id("a")).status, Status.Failed)
    assertEquals(none.ending, Ending.NoAnswer)
    assertEquals(calls.size, 4)   // b1+b2, b1 again, m, a
  }

  test("the engine refuses what the rules refuse, whoever wrote the plan") {
    val (ex, _) = scripted(j => ok(j.node, 1))
    def why(p: Plan, l: Limits = Limits()) = go(p, ex, limits = l)._1.ending match
      case Ending.Rejected(v) => v
      case e => fail(s"not rejected: $e")
    assert(why(Plan(Vector(node("x", Kind.Derive, List("y")), node("y", Kind.Derive, List("x")), node("a", Kind.Answer, List("x"))))).contains(Violation.Cycle))
    assertEquals(why(Plan(Vector(node("x", Kind.Derive, List("nope")), node("a", Kind.Answer, List("x"))))), List(Violation.Unknown(id("x"), id("nope"))))
    assert(why(plan, Limits(tokens = 300)).exists(_.isInstanceOf[Violation.OverBudget]))
    assertEquals(why(Plan(Vector(node("b", Kind.Derive), node("a", Kind.Answer, List("b"), how = How.Model("orchestrator"))))), List(Violation.OrchestratorAnswers(id("a"))))
    assertEquals(why(Plan(Vector(node("b", Kind.Derive)))), List(Violation.NoAnswer))
    assertEquals(why(plan, Limits(minLevels = 5)), List(Violation.TooFewLevels(3, 5)))
    assertEquals(why(Plan(Vector(node("a", Kind.Answer), node("a", Kind.Derive)))), List(Violation.Duplicate(id("a"))))
    // a reader's symbols read as a number: no option is one
    val reader = node("rd", Kind.Derive, schema = Schema.Choice(List("a", "b")))
    val taker = node("t", Kind.Derive, List("rd"), how = How.Code("pick"))
    val read = Plan(Vector(reader, taker, node("a", Kind.Answer, List("t"))))
    assert(read.check(Limits()).exists(_.isInstanceOf[Violation.ChoiceNotNumber]))
    val numeric = node("rn", Kind.Derive, schema = Schema.Choice(List("1", "2")))
    val readOk = Plan(Vector(numeric, taker.copy(deps = List(id("rn"))), node("a", Kind.Answer, List("t"))))
    assert(!readOk.check(Limits()).exists(_.isInstanceOf[Violation.ChoiceNotNumber]), "an option that is a number")
    // a route's reader names the candidates it depends on
    val two = node("rd2", Kind.Derive, schema = Schema.Choice(List("x", "y")))
    val route = node("rt", Kind.Derive, List("rd2", "x", "y"), how = How.Code("route"))
    val routed = Plan(Vector(two, node("x", Kind.Derive), node("y", Kind.Derive), route,
      node("ans", Kind.Answer, List("rt"))))
    assert(!routed.check(Limits()).exists(_.isInstanceOf[Violation.BadRoute]))
    val short = routed.copy(nodes = routed.nodes.map(n => if n.id == id("rt") then n.copy(deps = List(id("rd2"), id("x"))) else n))
    assert(short.check(Limits()).exists(_.isInstanceOf[Violation.BadRoute]), "y is no dep of the route")
  }

  test("a route sends on the dep its symbol names") {
    val rs = Vector(Result(id("x"), Status.Proved, Value.Num(1), Nil, 0, ""),
      Result(id("y"), Status.Proved, Value.Str("2"), Nil, 0, ""))
    val y = RemoteExec.routed(id("rt"), "y", rs, Schema.Number(""))
    assertEquals((y.status, y.value), (Status.Proved, Value.Num(2.0)))
    val none = RemoteExec.routed(id("rt"), "z", rs, Schema.Number(""))
    assertEquals(none.status, Status.Failed)
    assert(none.trace.contains("no route `z`"), none.trace)
  }

  test("after a level the orchestrator may extend the plan; an extension the rules refuse is dropped and counted") {
    // b1 is Refuted: the planner adds a node b3 and has the merge also rest on it
    val (ex, calls) = scripted(j => if j.node.id.value == "b1" then Result(j.node.id, Status.Refuted, Value.Num(0), Nil, 10, "") else ok(j.node, 7))
    var extended = 0
    val pl: Planner.Host = (p, results) =>
      if results.get(id("b1")).exists(_.status == Status.Refuted) && !p.byId.contains(id("b3")) then
        extended += 1
        Plan(p.nodes.filterNot(_.id.value == "m") ++ Vector(node("b3", Kind.Derive), node("m", Kind.Merge, List("b2", "b3"))))
      else p
    val (out, _) = go(plan, ex, pl)
    assertEquals(extended, 1)
    assertEquals(out.extensions, 1)
    assert(out.plan.byId.contains(id("b3")))
    assertEquals(out.ending, Ending.Answered)
    assertEquals(calls.map(_.map(_.node.id.value)).toList.flatten.count(_ == "b3"), 1)
    // an extension that drops a node already run is refused: the plan stays
    val bad: Planner.Host = (p, _) => Plan(p.nodes.filterNot(_.id.value == "b1"))
    val (kept, _) = go(plan, scripted(j => ok(j.node, 1))._1, bad)
    assert(kept.refusedExtensions.nonEmpty)
    assertEquals(kept.extensions, 0)
    assertEquals(kept.ending, Ending.Answered)
  }

  test("a failed node is repaired: the planner replaces it and the dependents rest on the replacement") {
    val (ex, calls) = scripted { j =>
      if j.node.id.value == "b1" then Result(j.node.id, Status.Failed, Value.Absent, Nil, 10, "b1 broke")
      else
        val v = if j.node.id.value == "m" || j.node.id.value == "a" then
          j.inputs.values.map(_.value).collect { case Value.Num(x) => x }.sum else 21
        ok(j.node, v) }
    var repairs = 0
    val pl: Planner.Host = (p, results) =>
      if results.get(id("b1")).exists(_.status == Status.Failed) && !p.byId.contains(id("b3")) then
        repairs += 1
        val rewired = p.nodes.filterNot(_.id.value == "b1").map { n =>
          if n.id.value == "m" then n.copy(deps = List(id("b2"), id("b3"))) else n }
        Plan(rewired :+ node("b3", Kind.Derive))
      else p
    val (out, _) = go(plan, ex, pl)
    assertEquals(repairs, 1)
    assertEquals(out.extensions, 1)
    assert(!out.plan.byId.contains(id("b1")))   // the failed node is gone from the plan, its result is kept
    assertEquals(out.results(id("b1")).status, Status.Failed)
    assertEquals(calls.flatten.find(_.node.id.value == "m").get.inputs.keySet, Set(id("b2"), id("b3")))
    assertEquals(calls.map(_.map(_.node.id.value)).toList.flatten.count(_ == "b3"), 1)
    assertEquals(out.ending, Ending.Answered)
    assertEquals(out.answer.map(_.value), Some(Value.Num(42.0)))
  }

  test("Run.execute carries the planner through: a host that extends adds its node") {
    val (ex, calls) = scripted(j => ok(j.node, 1))
    val pl: Planner.Host = (p, results) =>
      if results.size == 2 && !p.byId.contains(id("b3")) then Plan(p.nodes :+ node("b3", Kind.Derive, List("b1")))
      else p
    val (out, _) = Run.execute(plan, ex, Limits(), pl)
    assertEquals(out.extensions, 1)
    assertEquals(out.plan.nodes.map(_.id.value), Vector("b1", "b2", "m", "a", "b3"))
    assertEquals(out.ending, Ending.Answered)
    assertEquals(calls.map(_.map(_.node.id.value)).toList.flatten.count(_ == "b3"), 1)
  }

  test("an extending planner keeps the plan when the reply is not a plan, and the nodes it leaves out") {
    val reply = """{"nodes":[{"id":"b3","kind":"derive","goal":"one more","deps":["b1"],""" +
      """"schema":"number","how":"model"}]}"""
    // three nodes, so the extension still fits the plan's size cap
    val small = Plan(Vector(node("b1", Kind.Derive), node("b2", Kind.Derive),
      node("a", Kind.Answer, List("b1"), how = How.Code("pick"))))
    val next = RemotePlanner.read(reply, small)
    assertEquals(next.nodes.map(_.id.value), Vector("b1", "b2", "a", "b3"))
    assertEquals(next.byId(id("b3")).deps, List(id("b1")))
    assertEquals(RemotePlanner.read("no plan here", small), small)
  }

  test("an answer node that failed while a dependency is proved answers with its value") {
    val p = Plan(Vector(node("d", Kind.Derive, schema = Schema.Text),
      node("a", Kind.Answer, List("d"), schema = Schema.Number(""), how = How.Code("pick"))))
    val ex: Exec.Host = jobs => jobs.map { j =>
      if j.node.kind == Kind.Answer then Result(j.node.id, Status.Failed, Value.Absent, Nil, 0, "no number in it")
      else Result(j.node.id, Status.Proved, Value.Str("8 apples"), Nil, 10, "read 8") }
    val (out, _) = go(p, ex)
    assertEquals(out.ending, Ending.Answered)
    assertEquals(out.answer.map(_.value), Some(Value.Str("8 apples")))
    assert(out.results(id("a")).trace.contains("took the value of d"))
  }

  test("the plan's node cap is a knob: the prompt says it and a plan over it is refused") {
    assert(Planning.systemFor(4).contains("at most 4 nodes"))
    assert(Planning.systemFor(8).contains("at most 8 nodes"))
    val p = Plan(Vector(node("x1", Kind.Derive), node("x2", Kind.Derive), node("x3", Kind.Derive),
      node("x4", Kind.Derive), node("a", Kind.Answer, List("x1"), how = How.Code("pick"))))
    assert(Planning.tooMany(p, 4).exists(_.isInstanceOf[Violation.TooManyNodes]))
    assertEquals(Planning.tooMany(p, 5), Nil)
  }

  test("the plan as a proof: an answer rests on a check or a vote, and the error names the node") {
    val proof = Limits(proof = true)
    val raw = Plan(Vector(node("b1", Kind.Derive), node("b2", Kind.Derive, List("b1")),
      node("a", Kind.Answer, List("b2"), how = How.Code("pick"))))
    assertEquals(raw.check(proof), List(Violation.UnprovedAnswer(id("a"), List(id("b2")))))
    assertEquals(raw.check(Limits()), Nil)   // a fallback chain of thought is not held to it
    val checked = Plan(Vector(node("b1", Kind.Derive),
      node("c", Kind.Check, List("b1"), schema = Schema.Choice(List("yes", "no"))),
      node("a", Kind.Answer, List("c"), how = How.Code("pick"), schema = Schema.Text)))
    assertEquals(checked.check(proof), Nil)
    // a vote anywhere in what the answer rests on proves it, even through a merge
    val voted = Plan(Vector(node("b1", Kind.Derive), node("b2", Kind.Derive),
      node("v", Kind.Derive, List("b1", "b2"), how = How.Code("vote")),
      node("m", Kind.Merge, List("v")), node("a", Kind.Answer, List("m"), how = How.Code("pick"))))
    assertEquals(voted.check(proof), Nil)
    // the answer that votes is its own proof
    val selfVote = Plan(Vector(node("b1", Kind.Derive), node("b2", Kind.Derive),
      node("a", Kind.Answer, List("b1", "b2"), how = How.Code("vote"))))
    assertEquals(selfVote.check(proof), Nil)
  }

  test("the planner's host asks the model through Chat after a level, and its extension is counted") {
    val asked = scala.collection.mutable.Buffer.empty[String]
    val chat = new Chat("http://fake", "fake") {
      override def ask(system: String, user: String, maxTokens: Int, kind: String,
          format: Option[String]): (String, Int) =
        asked += user
        ("""{"nodes":[{"id":"b3","kind":"derive","how":"model","deps":["b1"],""" +
          """"schema":"number","goal":"one more"}]}""", 12)
    }
    val host = new RemotePlanner(chat, "the problem")
    // three nodes, so the extension still fits the plan's size cap
    val small = Plan(Vector(node("b1", Kind.Derive), node("b2", Kind.Derive),
      node("a", Kind.Answer, List("b1"), how = How.Code("pick"))))
    val next = host.extend(small, Map(id("b1") -> ok(node("b1", Kind.Derive), 1)))
    assertEquals(next.nodes.map(_.id.value), Vector("b1", "b2", "a", "b3"))
    assertEquals(next.byId(id("b3")).deps, List(id("b1")))
    assertEquals(host.spent, 12)
    assert(asked.head.contains("Results so far"))
    // a call that fails leaves the plan as it was: an extension is an improvement, not the run
    val broken = new RemotePlanner(new Chat("http://fake", "fake") {
      override def ask(system: String, user: String, maxTokens: Int, kind: String,
          format: Option[String]): (String, Int) = throw new RuntimeException("no host")
    }, "the problem")
    assertEquals(broken.extend(small, Map.empty), small)
  }

  test("a plan is repaired before it is refused: an answer node is added, an unknown dep dropped") {
    val r = Planning.repair(Plan(Vector(node("x", Kind.Derive, List("nope")))), "the problem")
    assertEquals(r.nodes.map(_.id.value), Vector("x", "answer"))
    assertEquals(r.byId(id("x")).deps, Nil)
    assertEquals(r.byId(id("answer")).deps, List(id("x")))
    assertEquals(r.check(Planning.limits), Nil)
    assertEquals(Planning.repair(plan), plan)   // a valid plan is left as it is
    // an answer with nothing before it gets a solve node, so the plan has two levels
    val lone = Planning.repair(Plan(Vector(node("a", Kind.Answer, how = How.Code("pick")))), "the problem")
    assertEquals(lone.nodes.map(_.id.value), Vector("solve", "a"))
    assertEquals(lone.byId(id("a")).deps, List(id("solve")))
    assertEquals(lone.check(Planning.limits), Nil)
  }

  test("a fallback plan solves the problem in one node and picks it") {
    val p = Planning.fallback("what is 2 + 2?", "num")
    assertEquals(p.nodes.map(_.id.value), Vector("solve", "answer"))
    assertEquals(p.byId(id("answer")).schema, Schema.Number(""))
    assertEquals(p.check(Planning.limits), Nil)
  }

  test("the plan grammar is asked of every planner, and a model served by Weft is named so") {
    assertEquals(Chat.grammarFor("mlx-community/Qwen4-35B-A3B-oQ4e-mtp"), Some("plan"))
    assertEquals(Chat.grammarFor("weft/x"), Some("plan"))
    assertEquals(Chat.weftName("Qwen4", Set("Qwen4", "weft/Qwen4")), "weft/Qwen4")
    assertEquals(Chat.weftName("weft/Qwen4", Set("weft/Qwen4")), "weft/Qwen4")
    assertEquals(Chat.weftName("Qwen4", Set("Qwen4")), "Qwen4")
  }

  test("a reply with trailing commas is read as a plan") {
    val text = """{"nodes":[{"id":"x","kind":"derive","how":"model","schema":"number","goal":"g",},]}"""
    val p = PlanJson.parse(text)
    assert(p.isRight, p)
    assertEquals(p.toOption.get.nodes.map(_.id.value), Vector("x"))
  }

  test("one gateway, one model: a second role on the first's endpoint takes its model, without its grammar") {
    val p = new Chat("http://127.0.0.1:8090", "big", Some("plan"))
    val c = Chat.oneModel(p, "http://127.0.0.1:8090/", "small")
    assertEquals((c.endpoint, c.model, c.grammar), ("http://127.0.0.1:8090", "big", None))
    assertEquals(Chat.oneModel(p, "http://127.0.0.1:8091", "small").model, "small")
    assertEquals(Chat.oneModel(p, "http://localhost:8090", "small").model, "big")
  }

  test("tokens and rounds are budgets") {
    val (ex, _) = scripted(j => ok(j.node, 1, tokens = 150))   // each node spends more than its declared 100
    assertEquals(go(plan, ex, limits = Limits(tokens = 700))._1.ending, Ending.Answered)
    assertEquals(go(plan, ex, limits = Limits(tokens = 450))._1.ending, Ending.OutOfTokens)
    assertEquals(go(plan, ex, limits = Limits(rounds = 2))._1.ending, Ending.OutOfRounds)
  }

  test("a calc node must be an expression over its own dependencies: refused before it runs") {
    val (ex, _) = scripted(j => ok(j.node, 1))
    def why(goal: String) = go(Plan(Vector(node("x", Kind.Derive), node("c", Kind.Derive, List("x"), how = How.Tool("calc")).copy(goal = goal),
      node("a", Kind.Answer, List("c"), how = How.Code("pick")))), ex)._1.ending
    assertEquals(why("$x * 2 + 1"), Ending.Answered)
    assert(why("the formula for the average").isInstanceOf[Ending.Rejected])
    assert(why("$y + 1").isInstanceOf[Ending.Rejected])   // y is not a dependency
  }

  test("Calc: precedence, powers, functions, the value of an earlier node") {
    def calc(e: String, v: (String, Double)*) =
      CalcSystem.run(Request("calc", e, v.map((k, x) => k -> Datum.Num(x)).toMap)).map(a => Datum.number(a.value).get)
    assertEquals(calc("2 + 3 * 4 ^ 2 / 8"), Right(8.0))
    assertEquals(calc("-($a - 1) * sqrt(16)", "a" -> 3.0), Right(-8.0))
    assertEquals(calc("max(2, ln(1) + 5) + min(1, 2)"), Right(6.0))
    assert(calc("1 +").isLeft)
    assert(calc("$nope").isLeft)
  }
