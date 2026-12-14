package weft.graph

class PlanGrammarSuite extends munit.FunSuite:
  private val alphabet = (' ' to '~').toVector

  /** a random walk through the grammar: at every step one of the characters it allows */
  private def walk(seed: Long, want: String = ""): String =
    val rnd = new scala.util.Random(seed)
    var mode = PlanGrammar.start(want)
    val sb = StringBuilder()
    var steps = 0
    while !mode.done do
      val ok = alphabet.flatMap(c => mode.next(c).map(c -> _))
      assert(ok.nonEmpty, s"a dead end after `${sb}`")
      val (c, m) = ok(rnd.nextInt(ok.length))
      sb += c; mode = m; steps += 1
      assert(steps < 30000, s"does not end: ${sb.take(200)}")
    sb.toString

  test("whatever the grammar lets a walk write is a plan that passes the rules") {
    for seed <- 1L to 400L do
      val text = walk(seed)
      val plan = PlanJson.parse(text).fold(e => fail(s"seed $seed: $e in `$text`"), identity)
      val violations = plan.check(Planning.proof)
      assert(violations.isEmpty, s"seed $seed: $violations in `$text`")
      assert(plan.nodes.last.kind == Kind.Answer)
      assert(plan.nodes.length <= PlanGrammar.maxNodes)
  }

  test("the answer's kind keeps schemas it cannot give out of the grammar") {
    for seed <- 1L to 60L do
      val word = PlanJson.parse(walk(seed, "str")).fold(e => fail(s"seed $seed: $e"), identity)
      val n = word.nodes.find(_.kind == Kind.Answer).get
      assert(!n.schema.isInstanceOf[Schema.Number], s"seed $seed: a number answer for a word")
      val number = PlanJson.parse(walk(seed, "num")).fold(e => fail(s"seed $seed: $e"), identity)
      val m = number.nodes.find(_.kind == Kind.Answer).get
      assert(!m.schema.isInstanceOf[Schema.Choice], s"seed $seed: a choice answer for a number")
  }

  /** is this text a whole plan the grammar can write? */
  private def walkable(text: String): Boolean =
    text.foldLeft(Option(PlanGrammar.start()))((m, c) => m.flatMap(_.next(c))).exists(_.done)

  test("the plan's shape: 4 nodes, a vote of two independent routes, a goal that says what it needs") {
    def plan(text: String): Plan = PlanJson.parse(text.stripMargin).fold(e => fail(e), identity)
    val five = plan(
      """{"nodes":[{"id":"a","kind":"derive","how":"model","deps":[],"schema":"number","goal":"the price 40"},
        |{"id":"b","kind":"derive","how":"model","deps":[],"schema":"number","goal":"the cost 25"},
        |{"id":"c","kind":"derive","how":"calc","deps":["a","b"],"schema":"number","goal":"$a-$b"},
        |{"id":"d","kind":"derive","how":"calc","deps":["c"],"schema":"number","goal":"30000/$c"},
        |{"id":"ans","kind":"answer","how":"pick","deps":["d"],"schema":"number","goal":""}]}""")
    assert(five.check(Planning.limits).exists(_.isInstanceOf[Violation.TooManyNodes]))
    assertEquals(five.check(Limits(minLevels = 2)), Nil)   // the plan is fine: it is the cap that refuses it
    def voted(deps: String, bDeps: String = "") = plan(
      s"""{"nodes":[{"id":"a","kind":"derive","how":"model","deps":[],"schema":"number","goal":"route one"},
         |{"id":"b","kind":"derive","how":"model","deps":[$bDeps],"schema":"number","goal":"route two"},
         |{"id":"v","kind":"derive","how":"vote","deps":[$deps],"schema":"number","goal":""},
         |{"id":"ans","kind":"answer","how":"pick","deps":["v"],"schema":"number","goal":""}]}""")
    assert(voted("\"a\"").check(Planning.limits).exists(_.isInstanceOf[Violation.WeakVote]), "one route is no vote")
    assert(voted("\"a\",\"b\"", "\"a\"").check(Planning.limits).exists(_.isInstanceOf[Violation.DependentVote]),
      "b rests on a: not a second opinion")
    assertEquals(voted("\"a\",\"b\"").check(Planning.limits), Nil)
    def model(goal: String) = plan(
      s"""{"nodes":[{"id":"a","kind":"derive","how":"model","deps":[],"schema":"number","goal":"the price 40"},
         |{"id":"b","kind":"derive","how":"model","deps":["a"],"schema":"number","goal":"$goal"},
         |{"id":"ans","kind":"answer","how":"pick","deps":["b"],"schema":"number","goal":""}]}""")
    assert(model("$a").check(Planning.limits).exists(_.isInstanceOf[Violation.NotSelfContained]),
      "a goal that is only a $id says nothing")
    assertEquals(model("the discount on $a: 10% off").check(Planning.limits), Nil)
    val blank = plan(
      """{"nodes":[{"id":"a","kind":"derive","how":"model","deps":[],"schema":"number","goal":""},
        |{"id":"ans","kind":"answer","how":"pick","deps":["a"],"schema":"number","goal":""}]}""")
    assert(blank.check(Planning.limits).exists(_.isInstanceOf[Violation.NoGoal]), "a node with no goal says nothing")
    // the fallback is one model step with the problem itself: a problem of digits only is still a self-sufficient goal
    assertEquals(Planning.fallback("12*12=?", "num").check(Planning.limits), Nil)
  }

  test("the grammar writes a route: a reader, its candidates, the one it names") {
    val text =
      """{"nodes":[{"id":"rd","kind":"derive","how":"model","deps":[],"schema":"choice:c","goal":"which route"},
        |{"id":"c","kind":"check","how":"model","deps":[],"schema":"choice:yes,no","goal":"is it right"},
        |{"id":"rt","kind":"derive","how":"route","deps":["rd","c"],"schema":"number","goal":""},
        |{"id":"ans","kind":"answer","how":"pick","deps":["c","rt"],"schema":"text","goal":""}]}""".stripMargin
        .replace("\n", "")
    assert(walkable(text))
    val p = PlanJson.parse(text).fold(e => fail(e), identity)
    assertEquals(p.check(Limits(minLevels = 2)), Nil, p.check(Limits(minLevels = 2)).mkString("; "))
  }

  test("the grammar writes only votes of independent routes and goals with words") {
    val a = """{"id":"a","kind":"derive","how":"model","deps":[],"schema":"number","goal":"route one"}"""
    val bFree = """{"id":"b","kind":"derive","how":"model","deps":[],"schema":"number","goal":"route two"}"""
    val bOnA = """{"id":"b","kind":"derive","how":"model","deps":["a"],"schema":"number","goal":"route two"}"""
    def voted(b: String, deps: String) =
      s"""{"nodes":[$a,$b,{"id":"v","kind":"derive","how":"vote","deps":[$deps],"schema":"number","goal":""},""" +
        """{"id":"ans","kind":"answer","how":"pick","deps":["v"],"schema":"number","goal":""}]}"""
    assert(walkable(voted(bFree, "\"a\",\"b\"")))
    assert(!walkable(voted(bFree, "\"a\"")), "a vote needs two routes")
    assert(!walkable(voted(bOnA, "\"a\",\"b\"")), "b rests on a")
    def model(goal: String) =
      s"""{"nodes":[$a,{"id":"b","kind":"derive","how":"model","deps":[],"schema":"number","goal":"$goal"},""" +
        """{"id":"ans","kind":"answer","how":"vote","deps":["a","b"],"schema":"number","goal":""}]}"""
    assert(walkable(model("the discount on $a: 10% off")))
    assert(!walkable(model("$a")), "a goal that is only a $id")
  }

  test("a written plan is accepted whole, and a broken one is not") {
    val good = """{"nodes":[{"id":"a","kind":"derive","how":"model","deps":[],"schema":"number",""" +
      """"goal":"the price"},""" +
      """{"id":"a2","kind":"derive","how":"model","deps":[],"schema":"number","goal":"the cost"},""" +
      """{"id":"v","kind":"derive","how":"vote","deps":["a","a2"],"schema":"number","goal":""},""" +
      """{"id":"b","kind":"answer","how":"calc","deps":["v"],"schema":"number","goal":"$v*(2+1)"}]}"""
    var m = PlanGrammar.start()
    for c <- good do m = m.next(c).getOrElse(fail(s"refused `$c` after ${good.take(good.indexOf(c))}"))
    assert(m.done)
    def refused(text: String): Boolean =
      text.foldLeft(Option(PlanGrammar.start()))((m, c) => m.flatMap(_.next(c))) match
        case Some(m) => !m.done
        case None => true
    assert(refused(good.replace("\"deps\":[\"a\",\"a2\"]", "\"deps\":[\"zz\"]")), "an unknown dependency")
    assert(refused(good.replace("\"id\":\"b\"", "\"id\":\"a\"")), "a repeated id")
    assert(refused(good.replace("$v*(2+1)", "Calculate the area")), "words in a calc goal")
    assert(refused(good.replace("\"deps\":[\"v\"]", "\"deps\":[]")), "an answer without a dependency")
    assert(refused(good.replace("$v", "$b")), "a variable that is no dependency")
  }

  test("the grammar keeps an unproved answer out: it rests on a check or a vote") {
    def refused(text: String): Boolean =
      text.foldLeft(Option(PlanGrammar.start()))((m, c) => m.flatMap(_.next(c))) match
        case Some(m) => !m.done
        case None => true
    val chain = """{"nodes":[{"id":"a","kind":"derive","how":"model","deps":[],"schema":"number",""" +
      """"goal":"the price"},""" +
      """{"id":"b","kind":"answer","how":"calc","deps":["a"],"schema":"number","goal":"$a*2"}]}"""
    assert(refused(chain), "a calc answer on a raw model step")
    // an answer voting is its own proof (over two independent routes)
    val voted = """{"nodes":[{"id":"a","kind":"derive","how":"model","deps":[],"schema":"number","goal":"the price"},""" +
      """{"id":"a2","kind":"derive","how":"model","deps":[],"schema":"number","goal":"the cost"},""" +
      """{"id":"b","kind":"answer","how":"vote","deps":["a","a2"],"schema":"number","goal":""}]}"""
    assert(!refused(voted))
    // a check before it is the proof a calc answer needs (the check's symbol is no number: the calc does not use it)
    val checked = chain.replace("""{"id":"b","kind":"answer","how":"calc","deps":["a"]""",
      """{"id":"c","kind":"check","how":"model","deps":["a"],"schema":"choice:yes,no","goal":"is it right"},""" +
        """{"id":"b","kind":"answer","how":"calc","deps":["c","a"]""")
    assert(!refused(checked))
  }
