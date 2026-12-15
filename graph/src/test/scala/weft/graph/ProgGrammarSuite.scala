package weft.graph

class ProgGrammarSuite extends munit.FunSuite:
  private val alphabet = ((' ' to '~').toVector ++ Vector('\n')).distinct

  /** a random walk through the grammar: at every step one of the characters it allows, a closing character more and
   * more as the text grows (so the nesting does not drift open forever), and a stop at a line boundary where a
   * program may end */
  private def walk(seed: Long, after: Int = 20000): String =
    val rnd = new scala.util.Random(seed)
    var mode: ProgGrammar.Mode = ProgGrammar.start
    val sb = StringBuilder()
    var steps = 0
    while steps < after && !(mode.done && rnd.nextInt(6) == 0) do
      val ok = alphabet.flatMap(c => mode.next(c).map(c -> _))
      assert(ok.nonEmpty, s"a dead end after `${sb.takeRight(200)}` (seed $seed)")
      val closers = ok.filter((c, _) => ")]}\n,;: \"'".contains(c))
      val (c, m) =
        if closers.nonEmpty && rnd.nextDouble() < math.min(0.9, steps / 1000.0) then
          closers(rnd.nextInt(closers.length))
        else ok(rnd.nextInt(ok.length))
      sb += c; mode = m; steps += 1
    assert(mode.done, s"no end within $after steps (seed $seed): `${sb.takeRight(200)}`")
    sb.toString

  test("whatever the grammar lets a walk write is a program that parses") {
    for seed <- 1L to 300L do
      val text = walk(seed)
      assertEquals(Prog.parse(text), Right(()), s"seed $seed: `$text`")
  }

  test("a real program is accepted whole, and its broken forms are not") {
    val good =
      """from math import comb
        |def f(n, k=2):
        |    total = 0
        |    for i in range(n):
        |        if i % k == 0 and i not in seen:
        |            total += comb(i, k)
        |        elif i in seen:
        |            total -= 1
        |        else:
        |            pass
        |    while total > 10:
        |        total = total // 2
        |    if total < 0: total = 0
        |    return total
        |seen = {1, 3, 5}
        |words = "a b c".split()
        |answer = f(6) + len([x * x for x in range(4) if x % 2])
        |""".stripMargin
    def walkText(text: String): Option[ProgGrammar.Mode] =
      text.foldLeft(Option(ProgGrammar.start))((m, c) => m.flatMap(_.next(c)))
    assert(walkText(good).exists(_.done), "a real program refused")
    assert(Prog.parse(good).isRight)
    def refused(text: String): Boolean = walkText(text).isEmpty
    assert(refused(good.replace("total = 0", "total = (0")), "an unclosed bracket")
    assert(refused(good.replace("total += comb(i, k)", "total @= comb(i, k)")), "a junk operator")
    assert(refused(good.replace("def f(n, k=2):", "def f(n, k=2)")), "a def without a colon")
    assert(refused(good.replace("    total = total // 2", "  total = total // 2")), "an odd indent")
    assert(refused(good.replace("answer = f(6)", "answer = f(6")), "an unclosed call")
    assert(refused(good.replace("total += comb(i, k)", "total += comb(i, k) +")), "a dangling operator")
  }

  test("the constraint takes a program token by token and a stop at its end") {
    val program = "answer = 6 * 7\n"
    val cs = program.distinct.sorted.toVector
    val stop = cs.size + 3
    val text: Int => String = i => if i < cs.size then cs(i).toString else "<stop>"
    def id(c: Char): Int = cs.indexOf(c)
    val c = new ProgConstraint(text, Set(stop))
    assert(!c.allows(stop), "an empty program is no program: a writer must name `answer`")
    for ch <- program do
      assert(c.allows(id(ch)), s"refused `$ch`")
      c.commit(id(ch))
    assert(c.complete)
    assert(c.allows(stop))
    assert(!new ProgConstraint(text, Set(stop)).allows(id('=')), "a line cannot start with `=`")
  }

  test("a stop is allowed at a line boundary of a complete program, and nowhere before it") {
    def at(text: String): (ProgGrammar.Mode, Vector[Boolean]) =
      var mode: ProgGrammar.Mode = ProgGrammar.start
      val dones = Vector.newBuilder[Boolean]
      for c <- text do
        dones += mode.done
        mode = mode.next(c).getOrElse(fail(s"refused `$c`"))
      (mode, dones.result())
    val (end, dones) = at("x = 1\ny = x + 2\n")
    assert(end.done)
    assert(dones(5), "a finished last line needs no newline")  // after `x = 1`, before its newline
    assert(!dones(4), "done after `x =`, an unfinished line")
    assert(dones(6), "not done after the first line")
    assert(!dones(13), "done after `y = x +`, an unfinished line")
    assert(end.done, "not done after the second line")
    val (inside, _) = at("if x:\n")
    assert(!inside.done, "a block header with no body is no place to stop")
  }

  test("prose after a finished program is not a program: the grammar refuses it, so only a stop can follow") {
    val prog = "x = 256\nfor _ in range(14):\n    if x % 2 == 0:\n        x = x // 2\n    else:\n        x = 3 * x + 1\n" +
      "answer = x\nprint(answer)\n"
    val m = prog.foldLeft(Option[ProgGrammar.Mode](ProgGrammar.start))((m, c) => m.flatMap(_.next(c)))
    assert(m.exists(_.done), "the program is complete and a stop is allowed")
    val prose = "Wait, let me just write the program directly. Actually I already did."
    val after = prose.foldLeft(m)((m, c) => m.flatMap(_.next(c)))
    assert(after.isEmpty, "prose after the program must die in the grammar")
    assert(ProgGrammar.start.next('#').isEmpty, "no comments: free text the grammar cannot bound")
    assert(Seq("a b", "a, b c", "foo bar\n").forall(t =>
      t.foldLeft(Option[ProgGrammar.Mode](ProgGrammar.start))((m, c) => m.flatMap(_.next(c))).isEmpty))
  }

  test("a writer's program may end only after it names `answer` (or prints): `import itertools` alone is no program") {
    def run(t: String) = t.foldLeft(Option[ProgGrammar.Mode](ProgGrammar.startForWriter))((m, c) => m.flatMap(_.next(c)))
    assert(!run("import itertools").get.done)
    assert(!run("import itertools\n").get.done)
    assert(!run("x = 3\n").get.done)
    assert(run("answer = 3").get.done)
    assert(run("import itertools\nanswer = str(1)\n").get.done)
    assert(run("x = 1\nprint(x)").get.done)
    assert(run("for i in range(3):\n    print(i)\n").get.done)
    assert(!run("answer =").get.done)
    assert(!run("answer").get.done, "a bare name is no assignment")
    assert(!run("answer\n").get.done)
    assert(!run("answer == 3").get.done)
    assert(run("answer=3").get.done)
    assert(run("answer += 3").map(_.done).isDefined)
  }

