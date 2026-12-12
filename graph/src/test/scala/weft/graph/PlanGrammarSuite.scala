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

  test("a written plan is accepted whole, and a broken one is not") {
    val good = """{"nodes":[{"id":"a","kind":"derive","how":"model","deps":[],"schema":"number",""" +
      """"goal":"the price"},""" +
      """{"id":"v","kind":"derive","how":"vote","deps":["a"],"schema":"number","goal":""},""" +
      """{"id":"b","kind":"answer","how":"calc","deps":["v"],"schema":"number","goal":"$v*(2+1)"}]}"""
    var m = PlanGrammar.start()
    for c <- good do m = m.next(c).getOrElse(fail(s"refused `$c` after ${good.take(good.indexOf(c))}"))
    assert(m.done)
    def refused(text: String): Boolean =
      text.foldLeft(Option(PlanGrammar.start()))((m, c) => m.flatMap(_.next(c))) match
        case Some(m) => !m.done
        case None => true
    assert(refused(good.replace("\"deps\":[\"a\"]", "\"deps\":[\"zz\"]")), "an unknown dependency")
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
    // the same answer voting is its own proof
    assert(!refused(chain.replace("\"how\":\"calc\"", "\"how\":\"vote\"").replace("$a*2", "")))
    // a check before it is the proof a calc answer needs
    val checked = chain.replace("""{"id":"b","kind":"answer","how":"calc","deps":["a"]""",
      """{"id":"c","kind":"check","how":"model","deps":["a"],"schema":"choice:yes,no","goal":"is it right"},""" +
        """{"id":"b","kind":"answer","how":"calc","deps":["c"]""").replace("$a*2", "$c*2")
    assert(!refused(checked))
  }
