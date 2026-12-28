package weft.steps

import okay.proof.{Certificate, Formula, Kernel, Sort, Theory}

class StepsSuite extends munit.FunSuite:
  private def ints(names: String*) = names.toList.map(Unknown(_, "", true))
  private def task(us: List[Unknown], ask: Ask, givens: String*) =
    Task("", us, givens.toList.map(g => Given(g, g)), ask)

  /** a script for a proposer; when it ends, it gives up */
  private def play(t: Task, moves: Move*): Run =
    var left = moves.toList
    val steps = Steps.of(t).fold(sys.error, identity)
    steps.solve(_ => { val m = left.headOption.getOrElse(Move.Drop); left = left.drop(1); (m, "") }, moves.length)
  extension (o: Outcome)
    private def solved: Boolean = o match
      case Outcome.Determined(Answer.Values(_, _, _, _)) => true
      case _ => false
    private def yes: Boolean = o match { case Outcome.Determined(Answer.Yes(_)) => true; case _ => false }
  private def verdicts(r: Run) = r.turns.map(_.verdict)

  test("statements: read, shown, and refused with a reason"):
    val st = Statement(List("x", "y"), Sort.Int)
    def s(t: String) = st.read(t).map(Statement.show(_, st.definitions))
    assertEquals(s("2x + 3*(y - 1) = 12"), Right("2*x + 3*(y - 1) = 12"))
    assertEquals(s("1 <= x < 5"), Right("1 <= x and x < 5"))
    assertEquals(s("not (x = 1 or y > 2)"), Right("x != 1 and y <= 2"))
    assertEquals(s("x mod 5 = 2"), Right("(x mod 5) = 2"))
    assertEquals(s("3 | x"), Right("(x mod 3) = 0"))
    assertEquals(s("x is even"), Right("(x mod 2) = 0"))
    assertEquals(s("x/2 + y/3 = 5"), Right("3*x + 2*y = 30"))
    assertEquals(s("x is an integer and x > 1"), Right("0 = 0 and 1 < x"))
    assertEquals(
      s("x >= 1; x, y are non-negative integers"),
      Right("1 <= x and (0 <= x and (0 <= y and (0 = 0 and 0 = 0)))")
    )
    assertEquals(s("max(x, y) - min(x, 2*y) >= 3"), Right("3 <= max(x, y) - min(x, 2*y)"))
    assertEquals(s("x and y are different"), Right("x != y"))
    assertEquals(s("x is a positive integer and y > 1"), Right("(0 < x and 0 = 0) and 1 < y"))
    assert(s("z = 1").left.exists(_.contains("not one of the unknowns")))
    assertEquals(s("1/x = 2"), Right("x != 0 and 1 = 2*x"))
    assertEquals(s("x = 1/(1/9 + 1/12)"), Right("7*x = 36"))
    assertEquals(s("x = 1/(1/9 - 1/4)"), Right("5*x = -36"))
    assertEquals(s("x = 90/y + 6/y"), Right("y != 0 and x*y = 96"))
    assertEquals(s("6/x < 2"), Right("(0 < x and 6 < 2*x) or (x < 0 and 2*x < 6)"))
    List("3 | 6/x", "max(1/x, 2) = 3", "x/0 = 1").foreach(t => assert(s(t).isLeft, t))
    assert(s("Ann's rate = 1/4").left.exists(_.contains("\"Ann's\" is words")))
    assert(s("x + 1").isLeft); assert(s("x = 1 2").isLeft); assert(s("").isLeft)

  test(
    "a step that follows is a fact; one that does not is met by an example; the answer is proved and shown possible"
  ):
    val r = play(
      task(ints("x", "y"), Ask.Find(List("x", "y")), "x + y = 12", "y = 2*x"),
      Move.Claim("x = 5"),
      Move.Claim("3*x = 12"),
      Move.Answer("x = 4 and y = 8")
    )
    assert(verdicts(r)(0).isInstanceOf[Verdict.NotSo], verdicts(r)(0))
    assertEquals(verdicts(r)(1), Verdict.Proved("3*x = 12"))
    r.outcome match
      case Outcome.Determined(Answer.Values(a, List(e), rests, proof)) =>
        assertEquals(a, "x = 4 and y = 8"); assertEquals(e, "x = 4, y = 8"); assertEquals(rests.length, 2)
        assert(Certificate.checkAlone(Certificate.of(proof)).isRight, "checked again from its text")
      case o => fail(o.toString)

  test("an answer that is only one of several is not accepted"):
    val t = task(ints("x"), Ask.Find(List("x")), "x*x = 9")
    val r = play(t, Move.Answer("x = 3"), Move.Answer("x = 3 or x = -3"))
    assertEquals(verdicts(r)(0), Verdict.NotSo("x = -3"))
    r.outcome match
      case Outcome.Determined(Answer.Values(_, es, _, _)) => assertEquals(es, List("x = 3", "x = -3"))
      case o => fail(o.toString)

  test("an answer that adds an impossible value is not accepted"):
    val r = play(task(ints("x"), Ask.Find(List("x")), "x + 1 = 4"), Move.Answer("x = 3 or x = 7"))
    assert(verdicts(r).head.toString.contains("not possible either: x = 7."), verdicts(r).head)

  test("cases must cover everything; those that contradict close by themselves; the one left holds outside"):
    val t = task(ints("n", "k"), Ask.Find(List("n")), "10 <= n <= 14", "n = 6*k + 4")
    val r = play(
      t,
      Move.Cases("n = 11 or n = 13"),
      Move.Cases("n = 10 or n = 11 or n = 12 or n = 13 or n = 14"),
      Move.Answer("n = 10")
    )
    assertEquals(verdicts(r)(0), Verdict.NotSo("n = 10, k = 1"))
    assert(verdicts(r)(1).toString.contains("so n = 10"), verdicts(r)(1)) // the one that fits is decided too
    assert(r.outcome.solved, r)

  test("an answer inside a branch is what the branch comes to; the judge says where that leaves one"):
    val t = task(ints("n", "a", "b", "c"), Ask.Find(List("n")), "0 <= n < 100", "n = 5*a + 3", "n = 7*b + 4", "n = 3*c")
    val r = play(
      t,
      Move.Cases("n < 50 or n >= 50"),
      Move.Cases("n = 18 or n < 18 or n > 18"),
      Move.Answer("n = 18"),
      Move.Answer("n = 18"),
      Move.Answer("n = 18")
    )
    assert(r.outcome.solved, r)
    assert(verdicts(r).mkString.contains("no branch is open now"), verdicts(r))

  test("a product that is zero has a factor that is; a step refused is not judged twice"):
    val t = task(ints("a", "b"), Ask.Find(List("a", "b")), "a >= 1 and b >= 1", "a*b = 84", "2*a + 2*b = 38", "a >= b")
    val r = play(
      t,
      Move.Claim("a + b = 19"),
      Move.Claim("a*(19 - a) = 84"),
      Move.Claim("a^2 - 19*a + 84 = 0"),
      Move.Claim("(a - 7)*(a - 12) = 0"),
      Move.Claim("a = 7"),
      Move.Claim("a = 7"),
      Move.Cases("a - 7 = 0 or a - 12 = 0"),
      Move.Answer("a = 12 and b = 7"),
      Move.Answer("a = 12 and b = 7")
    )
    assert(verdicts(r)(4).isInstanceOf[Verdict.NotSo], verdicts(r)(4))
    assert(verdicts(r)(5).isInstanceOf[Verdict.Unfit], verdicts(r)(5))
    assert(r.outcome.solved, r)

  test("integers between bounds: a square that is none, and all the squares there are"):
    val t = task(ints("a", "b"), Ask.Find(List("a", "b")), "a^2 + b^2 = 325", "a >= 1 and b >= 1", "a < b")
    val r = play(t, Move.Suppose("a = 2"), Move.Claim("a = 1 or a = 6 or a = 10"),
      Move.Answer("(a = 1 and b = 18) or (a = 6 and b = 17) or (a = 10 and b = 15)"))
    assert(verdicts(r)(0).toString.contains("so a != 2"), verdicts(r)(0))
    assert(r.outcome.solved, r)
    val d = task(ints("a", "b"), Ask.Find(List("a", "b")), "a^2 - b^2 = 45", "a >= 1 and b >= 1")
    val q = play(d, Move.Claim("a - b >= 1"), Move.Answer("(a = 23 and b = 22) or (a = 9 and b = 6)"),
      Move.Answer("(a = 23 and b = 22) or (a = 9 and b = 6) or (a = 7 and b = 2)"))
    assertEquals(verdicts(q)(1), Verdict.NotSo("a = 7, b = 2"))
    assert(q.outcome.solved, q)

  test("a case that leaves one value closes by itself; 'impossible' in words is met by an example"):
    val t = task(ints("a", "b", "c"), Ask.Find(List("a", "b", "c")), "a + b + c = 12", "3*a + 5*b + 9*c = 60",
      "a >= 1 and b >= 1 and c >= 1")
    val r = play(t, Move.Cases("c = 1 or c = 2 or c = 3"))
    assert(verdicts(r)(0).toString.contains("(a = 6 and (b = 3 and c = 3))"), verdicts(r)(0))
    val u = play(t, Move.Suppose("c < 3"), Move.Conclude("This case is impossible."))
    assert(verdicts(u)(1).isInstanceOf[Verdict.NotSo], verdicts(u)(1))

  test("the largest and the smallest of some: said, computed in examples, reasoned with"):
    val t = task(ints("h", "t", "u"), Ask.Find(List("h", "t", "u")), "1 <= h <= 9 and 0 <= t <= 9 and 0 <= u <= 9",
      "100*h + 10*t + u = 28*(h + t + u)", "max(h, t, u) - min(h, t, u) >= 3", "u = max(h, t, u)")
    val want =
      for h <- 1 to 9; t <- 0 to 9; u <- 0 to 9
        if 100 * h + 10 * t + u == 28 * (h + t + u) && u >= h && u >= t && u - h.min(t) >= 3
      yield s"h = $h and t = $t and u = $u"
    val r = play(t, Move.Claim("max(h, t) <= u"), Move.Answer(want.dropRight(1).mkString("(", ") or (", ")")),
      Move.Answer(want.mkString("(", ") or (", ")")))
    assert(verdicts(r)(0).isInstanceOf[Verdict.Proved], verdicts(r)(0))
    assert(verdicts(r)(1).isInstanceOf[Verdict.NotSo], verdicts(r)(1))
    assert(r.outcome.solved, r)
    val m = task(ints("a", "b"), Ask.Prove("max(a, b) + min(a, b) = a + b"), "a >= 0")
    assert(play(m, Move.Answer("")).outcome.yes)

  test("disjunctions nested to the left: claimed, and gone through as cases"):
    val t = task(ints("x", "y"), Ask.Find(List("x")), "0 <= x <= 2", "x != 0", "y = x")
    val r = play(t, Move.Claim("(x <= 1 and y = 0) -> x = 0"), Move.Cases("(x = 0 or x = 1) or x = 2"),
      Move.Conclude("x = 1"), Move.Conclude("x = 2"), Move.Answer("x = 1 or x = 2"))
    assert(verdicts(r)(0).isInstanceOf[Verdict.Proved], verdicts(r)(0))
    assert(r.outcome.solved, r)

  test("a product of unknowns: found and proved, and in bounded time"):
    val t = task(ints("n", "m"), Ask.Find(List("n")), "n * m = 182", "m = n + 1", "n >= 1", "m >= 1")
    val t0 = System.nanoTime()
    val r = play(t, Move.Claim("n^2 + n = 182"), Move.Claim("n = 12"), Move.Answer("n = 13"))
    assert(verdicts(r)(1).isInstanceOf[Verdict.NotSo], verdicts(r)(1))
    assert(r.outcome.solved, r)
    assert((System.nanoTime() - t0) / 1e9 < 15, "slow")

  test("a supposition that contradicts itself proves the opposite; a conclusion under it stays conditional"):
    // asked for x: were it asked whether x <= 5, that would be seen before the first step
    val t = task(ints("x", "y"), Ask.Find(List("x")), "x + y = 10", "y >= 5")
    val r = play(t, Move.Suppose("x > 5"))
    assert(verdicts(r)(0).toString.contains("so x <= 5"), verdicts(r)(0))
    assert(play(t.copy(ask = Ask.Prove("x <= 5"))).outcome.yes)
    val c = play(
      task(ints("x", "y"), Ask.Find(List("x")), "x + y = 10"),
      Move.Suppose("x > 3"),
      Move.Conclude("y < 7")
    )
    assert(verdicts(c)(1).toString.contains("so x <= 3 or y < 7"), verdicts(c)(1))

  test("what only a branch knows is not known outside it"):
    val r = play(
      task(ints("x", "y"), Ask.Find(List("x")), "x + y = 10"),
      Move.Suppose("x = 3"),
      Move.Claim("y = 7"),
      Move.Drop,
      Move.Claim("y = 7")
    )
    assertEquals(verdicts(r)(1), Verdict.Proved("y = 7"))
    assert(verdicts(r)(3).isInstanceOf[Verdict.NotSo], verdicts(r)(3))

  test("examples are an observation, not a fact"):
    val r = play(task(ints("x", "y"), Ask.Find(List("x")), "x + y = 10"), Move.Try("x = 3"), Move.Claim("x = 3"))
    assertEquals(verdicts(r)(0), Verdict.Seen("small examples that fit: x = 3, y = 7 (this proves nothing)"))
    assert(verdicts(r)(1).isInstanceOf[Verdict.NotSo])

  test("the largest value: the bound proved, and reached"):
    val t = task(ints("x", "y"), Ask.Max("x + y"), "x + 2*y <= 14", "3*x + y <= 18", "x >= 0", "y >= 0")
    val r = play(t, Move.Answer("8"), Move.Answer("10"), Move.Answer("x + y = 9"))
    assert(verdicts(r)(0).isInstanceOf[Verdict.NotSo], "8 is not the largest")
    assert(verdicts(r)(1).isInstanceOf[Verdict.Open], "10 is a bound, not reached")
    r.outcome match
      case Outcome.Determined(Answer.Values(a, es, _, _)) =>
        assertEquals(a, "x + y <= 9")
        assertEquals(es, List("x = 4, y = 5"))
      case o => fail(o.toString)

  test("two readings compared: the same said otherwise, and a difference with its example"):
    val t = task(ints("a", "b"), Ask.Find(List("a", "b")), "a - b = 3", "a >= 0", "b >= 0")
    def other(gs: String*) = t.copy(givens = gs.toList.map(g => Given(g, g)))
    assertEquals(Reading.compare(t, other("b = a - 3", "b >= 0")), Right(Nil))
    val Right(List(d)) = Reading.compare(t, other("b = a - 3", "a >= 0")): @unchecked
    assertEquals((d.says, d.byFirst), ("b >= 0", true)); assertEquals(d.example, Some("a = 0, b = -3"))
    assert(Reading.compare(t, t.copy(ask = Ask.Find(List("a")))).exists(_.nonEmpty))

  test("readings in dispute: an answer that hangs on the disputed condition is not given as the answer"):
    val t = task(ints("a", "b"), Ask.Find(List("a", "b")), "a + b = 5", "a*b = 6")
    val both = Move.Answer("(a = 2 and b = 3) or (a = 3 and b = 2)")
    assert(play(t, both).outcome.solved)
    def with_(says: String) = t.copy(others = List(t.givens :+ Given("", says)))
    assert(play(with_("a < b"), both).outcome.isInstanceOf[Outcome.Open], "breaks an example")
    assert(play(with_("a >= 0"), both).outcome.solved, "changes nothing")
    val s = t.copy(givens = t.givens :+ Given("", "a < b"), others = List(t.givens))
    assert(play(s, Move.Answer("a = 2 and b = 3")).outcome.isInstanceOf[Outcome.Open], "the proof uses it")
    // the same condition written otherwise: what hangs on it is seen by meaning
    val u = task(ints("a", "b"), Ask.Find(List("a")), "0 <= a <= 5 and a = b", "a - b >= 1 or b >= a + 1")
    assert(play(u, Move.Drop).outcome.isInstanceOf[Outcome.Contradictory])
    assert(play(u.copy(others = List(u.givens.take(1))), Move.Drop).outcome.isInstanceOf[Outcome.Open])
    val same = List(Given("", "a = b and a >= 0 and a <= 5"), Given("", "a != b"))
    assert(play(u.copy(others = List(same)), Move.Drop).outcome.isInstanceOf[Outcome.Contradictory])

  test("a value that cannot be is named, and a linear bound over many whole numbers is proved"):
    val n = task(ints("n", "a", "b", "c"), Ask.Find(List("n")), "100 <= n <= 600", "n = 9*a + 5", "n = 10*b + 6",
      "n = 8*c")
    val r = play(n, Move.Answer("n = 176 or n = 248 or n = 536"), Move.Answer("n = 176 or n = 536"))
    assert(verdicts(r)(0).toString.contains("not possible either: n = 248."), verdicts(r)(0))
    assert(r.outcome.solved, r)
    val b = task(ints("t", "s", "a"), Ask.Max("25*t + 28*s + 11*a"), "5*t + 5*s + 12*a <= 49",
      "9*t + 7*s + 10*a <= 61", "t >= 0 and s >= 0 and a >= 0")
    assert(play(b, Move.Answer("224")).outcome.solved)
    val c = task(ints("a", "b", "c"), Ask.Min("a + b + c"), "5*a + 11*b + 12*c = 248", "a >= 0 and b >= 0 and c >= 0")
    assert(play(c, Move.Answer("21")).outcome.solved)

  test("the best example so far is shown to the proposer"):
    val t = task(ints("x", "y"), Ask.Max("x + y"), "x + 2*y <= 14", "3*x + y <= 18", "x >= 0", "y >= 0")
    var best = List.empty[Option[String]]
    val moves = Iterator(Move.Try("x = 0 and y = 0"), Move.Answer("9"))
    Steps.of(t).toOption.get.solve(v => { best ::= v.best; (moves.next(), "") }, 2)
    assertEquals(best.head, best(1))
    assert(best.head.exists(_.contains("x = 4, y = 5 (x + y = 9)")), best)

  // made for this test, not of a measured set
  val load = task(ints("t", "s", "l"), Ask.Max("13*t + 27*s + 22*l"), "9*t + 12*s + 7*l <= 59",
    "8*t + 9*s + 10*l <= 66", "t >= 0 and s >= 0 and l >= 0")
  test("the largest: the best example is climbed to before the first step, and is the true one"):
    val all = for t <- 0 to 8; s <- 0 to 8; l <- 0 to 8 if 9 * t + 12 * s + 7 * l <= 59 && 8 * t + 9 * s + 10 * l <= 66
    yield 13 * t + 27 * s + 22 * l
    var best = Option.empty[String]
    val r = Steps.of(load).toOption.get.solve(v => { best = v.best; (Move.Answer(all.max.toString), "") }, 1)
    assert(best.exists(_.contains(s"= ${all.max})")), best)
    assert(r.outcome.solved, r)
    val least = task(ints("a", "b", "c"), Ask.Min("a + b + c"),
      "5*a + 11*b + 12*c = 248", "a >= 0 and b >= 0 and c >= 0")
    Steps.of(least).toOption.get.solve(v => { best = v.best; (Move.Drop, "") }, 1)
    assert(best.exists(_.contains("= 21)")), best)

  test("the largest of rationals; and where there is no largest, the climb ends"):
    var best = Option.empty[String]
    def look(t: Task) = Steps.of(t).toOption.get.solve(v => { best = v.best; (Move.Drop, "") }, 1)
    look(task(List(Unknown("x", "", false), Unknown("y", "", false)), Ask.Max("x + y"), "2*x <= 7", "y <= 2"))
    assert(best.exists(_.contains("= 11/2)")), best)
    look(task(ints("x"), Ask.Max("x"), "x >= 3"))
    assert(best.nonEmpty)

  test("a case that can hold nothing better than the best example closes by itself"):
    val r = play(load, Move.Cases("t = 0 or t = 1 or t >= 2"))
    assert(verdicts(r).head.toString.contains("no branch is open now"), verdicts(r))

  test("what is claimed in a branch and holds in every case is known outside it"):
    val t = task(ints("x", "y"), Ask.Max("x + y"), "x + 2*y <= 14", "3*x + y <= 18", "x >= 0", "y >= 0")
    val r = play(t, Move.Suppose("x <= 2"), Move.Claim("x + y <= 9"))
    assert(verdicts(r)(1).toString.contains("in every case"), verdicts(r)(1))
    assert(verdicts(r)(1).toString.contains("the whole answer"), "nothing is left to say")
    assert(r.outcome.solved, r)

  test("a remainder and bounds: the values are counted out, and proved to be all"):
    val t = task(ints("n"), Ask.Find(List("n")), "100 <= n <= 700", "n mod 11 = 4", "n mod 20 = 9")
    // the first step is plain, and nobody is asked for a move
    def alone(t: Task) = Steps.of(t).fold(sys.error, identity)
      .solve(_ => fail("a proposer was needed"), 1, plain = true).outcome match
        case Outcome.Determined(Answer.Values(_, es, _, _)) => es
        case o => fail(o.toString)
    val all = (100 to 700).filter(n => n % 11 == 4 && n % 20 == 9).toList
    assertEquals(alone(t), all.map(n => s"n = $n"))
    // and an unknown told by it
    val more = t.copy(unknowns = ints("n", "k"), ask = Ask.Find(List("n", "k")),
      givens = t.givens :+ Given("", "k = n - 9"))
    assertEquals(alone(more), all.map(n => s"n = $n, k = ${n - 9}"))

  test("facts with 'or' that are not needed do not stand in the way of a proof"):
    val t = task(ints("n"), Ask.Find(List("n")), "100 <= n <= 1300", "n mod 10 = 3", "n mod 7 = 5", "n mod 9 = 2",
      "(n mod 10 = 3 and n mod 7 = 5) -> n mod 70 = 33", "(n mod 70 = 33 and n mod 9 = 2) -> n mod 630 = 173",
      "(n mod 10 = 3 and n mod 7 = 5 and n mod 9 = 2) -> n mod 630 = 173")
    val from = System.nanoTime()
    val r = play(t, Move.Answer("n = 173 or n = 803"))
    assert(r.outcome.solved, r)
    assert(System.nanoTime() - from < 3e9.toLong)

  test("an outvoted reading that lost a number it quotes is put right there, and doubted no less elsewhere"):
    val prose = "A cart takes at most 31 kg and 20 litres. A jar weighs 3 kg and fills 2 litres."
    val good = List(Given("at most 31 kg", "3*a <= 31"), Given("and 20 litres", "2*a <= 20"))
    val slip = Given("at most 31 kg and 20 litres", "3*a <= 20 and 2*a <= 20")
    val t = Task(prose, ints("a"), good, Ask.Max("a"))
    assertEquals(Reading.repaired(List(slip), t), good)
    assert(Reading.doubts(t.copy(givens = List(slip))).head.contains("has 31"))
    assertEquals(Reading.doubts(t), Nil)
    val real = Given("A jar", "a <= 5")
    assertEquals(Reading.repaired(List(slip, real), t), real :: good)
    assertEquals(Reading.repaired(List(real), t), List(real))
    def end(others: List[Given]) = play(t.copy(others = List(Reading.repaired(others, t))), Move.Answer("10")).outcome
    assert(end(List(slip)).solved)
    assert(end(List(slip, real)).isInstanceOf[Outcome.Open], "the real doubt is kept")

  private def reals(ns: String*) = ns.toList.map(Unknown(_, "", false))

  test("a square is not negative: a form shown to be a sum of squares; one that is not is met by an example"):
    // 5x^2 - 6xy + 3y^2 = 5(x - 3y/5)^2 + 6y^2/5
    val t = task(reals("x", "y"), Ask.Decide("5*x*x + 3*y*y >= 6*x*y"))
    val r = play(t, Move.Claim("5*(5*x*x + 3*y*y - 6*x*y) = (5*x - 3*y)*(5*x - 3*y) + 6*y*y"))
    assert(r.outcome.yes, r)
    assertEquals(play(t.copy(ask = Ask.Decide("5*x*x + y*y >= 5*x*y"))).outcome,
      Outcome.Determined(Answer.No("x = 1, y = 2")))
    // nothing false of squares
    val j = Judge(); val st = Statement(List("x", "y"), okay.proof.Sort.Dec)
    for f <- List("x*x > 0", "x*x >= x", "x*x + y*y > x*y", "x*x*x >= 0", "x*x >= 1 or y*y >= 1") do
      assertEquals(Engines.of(j, st.variables, Set.empty, Nil).follows(st.read(f).toOption.get, Nil), None, f)

  test("the remainders of one unknown by two numbers; a case where what is asked is one value closes by itself"):
    val t = task(ints("n", "r"), Ask.Find(List("r")), "n mod 11 = 3", "r = (n^2 + 4*n) mod 5")
    val r = play(t, Move.Cases((0 to 4).map(k => s"n mod 5 = $k").mkString(" or ")))
    val want = (0 to 54).filter(_ % 11 == 3).map(n => (n * n + 4 * n) % 5).toSet.map(k => s"r = $k")
    r.outcome match
      case Outcome.Determined(Answer.Values(_, es, _, _)) => assertEquals(es.map(_.split(", ").last).toSet, want)
      case o => fail(s"$o ${verdicts(r)}")

  test("a doubt of the other reading that changes no value answered does not hold it back; one that does, does"):
    val t = task(ints("n", "r"), Ask.Find(List("r")), "n mod 6 = 1", "r = (n*n) mod 4")
    def end(other: String) = play(t.copy(others = List(t.givens :+ Given("", other))),
      Move.Cases("n mod 4 = 0 or n mod 4 = 1 or n mod 4 = 2 or n mod 4 = 3")).outcome
    assert(end("n >= 0").solved, end("n >= 0"))
    assert(end("r > 1").isInstanceOf[Outcome.Open], end("r > 1"))

  test("what is asked, however it is written"):
    val ns = List("a", "b", "s")
    for w <- List("s", "find s", "s = a^3 + b^3", "s where s is their sum", "unknown s", "s, a condition s = a + b") do
      assertEquals(Model.named(w, ns), List("s"), w)
    assertEquals(Model.named("a, b", ns), List("a", "b")); assertEquals(Model.named("a, b and s", ns), ns)
    assertEquals(Model.named("a and b, in this order", ns), List("a", "b"))
    // not a name: refused, not guessed
    assertNotEquals(Model.named("a + b", ns), List("a")); assertNotEquals(Model.named("a*b", ns), List("a"))
    assertEquals(Model.expression("the largest s"), "s"); assertEquals(Model.expression("the expression l*w"), "l*w")
    assertEquals(Model.expression("max(a, b)"), "max(a, b)"); assertEquals(Model.expression("2*x + y"), "2*x + y")
    val t = task(reals("l", "w", "s"), Ask.Max("s"), "2*l + 3*w = 12", "s = l*w")
    assertEquals(Reading.compare(t, t.copy(ask = Ask.Max("l*w"))), Right(Nil))
    assert(Reading.compare(t, t.copy(ask = Ask.Max("l + w"))).exists(_.nonEmpty))

  test("readings that ask different questions: one more must agree, or the answer is not given as the answer"):
    val prose = "An integer leaves 1 when divided by 5. What can its square leave when divided by 5?"
    def reply(kind: String, says: String) =
      s"""{"unknowns": [{"name": "n", "meaning": "it", "kind": "integer"},
         |{"name": "r", "meaning": "rest", "kind": "integer"}],
         |"givens": [{"quote": "leaves 1 when divided by 5", "says": "n mod 5 = 1"},
         |{"quote": "its square leave when divided by 5", "says": "r = (n*n) mod 5"}],
         |"ask": {"kind": "$kind", "says": "$says"}}""".stripMargin
    val (no, yes) = (reply("decide", "r >= 0"), reply("find", "r"))
    def read(rs: String*) =
      val it = rs.iterator
      val t = Model((_, _, _, _) => it.next()).read(prose).fold(sys.error, identity)
      assert(!it.hasNext); t
    val wrong = read(no, yes, no, yes)
    assertEquals(wrong.asks, List(Ask.Find(List("r"))))
    assert(play(wrong).outcome.isInstanceOf[Outcome.Open], play(wrong))
    val right = read(no, yes, yes, yes)
    assertEquals((right.ask, right.asks), (Ask.Find(List("r")), Nil))
    assert(play(right, Move.Claim("r = 1")).outcome.solved)
    assertEquals(read(yes, yes).asks, Nil)

  test("a name another reading has no use for is no doubt; what it says of others is"):
    val t = task(ints("a", "s"), Ask.Decide("s mod 4 != 2"), "s = a^2")
    def end(others: String*) = play(t.copy(others = List(others.toList.map(Given("", _)))),
      Move.Cases("a mod 2 = 0 or a mod 2 = 1"))
    assert(end("a >= 0 or a < 0").outcome.yes, end("a >= 0 or a < 0"))
    assert(end("s = a^2 + 1").outcome.isInstanceOf[Outcome.Open])

  test("the examples there are, shown first; not where they are many"):
    var found = List.empty[String]
    def look(t: Task) = Steps.of(t).toOption.get.solve(v => { found = v.found; (Move.Drop, "") }, 1)
    look(task(ints("a", "b"), Ask.Find(List("a", "b")), "a*b = 6*(a + b)", "1 <= a and a <= b"))
    assertEquals(found.toSet, Set((7, 42), (8, 24), (9, 18), (10, 15), (12, 12)).map((a, b) => s"a = $a and b = $b"))
    look(task(ints("a", "b"), Ask.Find(List("a", "b")), "a + b = 100", "1 <= a and a <= b"))
    assertEquals(found, Nil)

  test("of several things claimed at once the wrong one is named"):
    val r = play(task(ints("x", "y"), Ask.Find(List("x")), "x + y = 9", "x - y = 1"), Move.Claim("2*x = 10 and y = 5"))
    assertEquals(verdicts(r).head, Verdict.NotSo("x = 5, y = 4 [not so there: y = 5]"))

  test("real numbers no fraction is: the answer is proved, and that there are such numbers is shown"):
    val t = task(reals("a", "b", "s"), Ask.Find(List("s")), "a + b = 11", "a*b = 7", "s = a^3 + b^3")
    val r = play(t, Move.Claim("s = (a + b)*((a + b)*(a + b) - 3*a*b)"), Move.Claim("s = 11*(11*11 - 3*7)"))
    r.outcome match
      case Outcome.Determined(Answer.Values(a, List(e), _, _)) =>
        assertEquals(a, "s = 1100")
        assert(e.contains("a ≈ "), e)
      case o => fail(s"$o ${verdicts(r)}")
    // no real numbers: never said to be possible
    val none = play(t.copy(givens = List("a + b = 2", "a*b = 7", "s = a^3 + b^3").map(g => Given(g, g))),
      Move.Claim("s = (a + b)*((a + b)*(a + b) - 3*a*b)"), Move.Claim("s = -34"), Move.Answer("s = -34"))
    assert(!none.outcome.solved, none.outcome)
    // a condition the solution breaks, and one it keeps
    def also(g: String) = play(t.copy(givens = t.givens :+ Given(g, g)), Move.Claim("s = 1100"),
      Move.Answer("s = 1100")).outcome
    assert(also("a > 0 and b > a").solved)
    assert(!also("a > 11").solved)
    // another reading under which there are none
    val other = t.copy(others = List(t.givens :+ Given("", "a > 11")))
    assert(play(other, Move.Claim("s = (a + b)*((a + b)*(a + b) - 3*a*b)"), Move.Claim("s = 1100")).outcome
      .isInstanceOf[Outcome.Open])

  test("a remainder of a sum without brackets is asked about; 'for all' of a statement about any numbers is let be"):
    val st = Statement(List("n"), okay.proof.Sort.Int)
    assert(st.read("n^2 + 3*n mod 4 = 1").left.exists(_.contains("brackets")))
    assert(st.read("(n^2 + 3*n) mod 4 = 1").isRight && st.read("n mod 4 + 1 = 2").isRight)
    assert(st.read("1 + (n mod 4) = 2").isRight)
    assertEquals(Statement.unquantified("3 | (n^3 - n) for all integers n"), "3 | (n^3 - n)")
    assertEquals(Statement.unquantified("for all real x, x*x >= 0"), "x*x >= 0")
    assertEquals(Statement.unquantified("x*x >= 0 is always true for any x"), "x*x >= 0")

  test("a condition quotes the prose; a number of the prose used nowhere is pointed at"):
    val prose = "Ann has 3 more coins than Bob. Together they have 21."
    val t = Task(
      prose,
      ints("a", "b"),
      List(
        Given("Ann has 3 more coins than Bob", "a = b + 3"),
        Given("in total 21", "a + b = 21")
      ),
      Ask.Find(List("a", "b"))
    )
    assertEquals(Reading.faults(t).length, 1, Reading.faults(t))
    assertEquals(Reading.faults(t.copy(givens = t.givens.take(1))).length, 1)
    assertEquals(
      Reading.faults(t.copy(givens = List(t.givens.head, Given("Together they have 21", "a + b = 21")))),
      Nil
    )

  test("conditions that contradict each other; a yes-or-no question answered by an example"):
    assert(play(
      task(ints("n"), Ask.Find(List("n")), "n mod 4 = 1", "n is even"),
      Move.Drop
    ).outcome.isInstanceOf[Outcome.Contradictory])
    val no = play(task(ints("n"), Ask.Decide("n*n > n"), "n >= 0"), Move.Answer(""))
    assertEquals(no.outcome, Outcome.Determined(Answer.No("n = 0")))

  test("two statements with '->' stay two; 'c/2 is an integer' says that c is even"):
    val st = Statement(List("a", "b", "c"), Sort.Int)
    def s(t: String) = st.read(t).map(Statement.show(_, st.definitions))
    assertEquals(s("a = 1 -> b = c; a = 0 -> b != c"), s("(a = 1 -> b = c) and (a = 0 -> b != c)"))
    assertEquals(s("a = 1 -> (b = 0; c = 1);"), s("a = 1 -> (b = 0 and c = 1)"))
    assertEquals(s("a = 1 -> b = c and a = 0 -> b != c"), s("(a = 1 -> b = c) and (a = 0 -> b != c)"))
    assertEquals(
      s("(a = 1) -> ((b = 1) -> (c = 0)) and (a = 0) -> not ((b = 1) -> (c = 0))"),
      s("(a = 1 -> (b = 1 -> c = 0)) and (a = 0 -> (b = 1 and c != 0))")
    )
    // where the second begins is not plain
    assert(s("a = 1 -> b = c and b = 2 and a = 0 -> b != c").left.exists(_.contains("brackets")))
    assert(s("a = 1 -> b = 1 -> c = 1").left.exists(_.contains("brackets")))
    assertEquals(s("c/2 is an integer"), Right("(c mod 2) = 0"))

  test("a quantity worked out and used nowhere is asked about; '1 times' loses no number"):
    def t(second: String) = Task("", ints("b", "c", "b1", "c1", "b2"),
      List(Given("", "b1 = b/2 - 4 and c1 = c + b/2 + 4"), Given("", s"b2 = $second + c1/3 + 2; b2 = 40; c1 >= 0")),
      Ask.Find(List("b", "c")))
    assertEquals(Reading.doubts(t("b")).map(_.take(5)), List("b1 is"))
    assertEquals(Reading.doubts(t("b1")), Nil)
    val once = Task("", ints("a", "r"), List(Given("plus 1 times the square", "r = a^2")), Ask.Find(List("r")))
    assertEquals(Reading.doubts(once), Nil)

  test("|a - b| is said; a factor added, and a condition that says nothing, are asked about"):
    val st = Statement(List("a", "b"), Sort.Int)
    assertEquals(st.read("|a - b| = 2"), st.read("abs(a - b) = 2"))
    assertEquals(st.read("3 | a and 5 | b"), st.read("a mod 3 = 0 and b mod 5 = 0"))
    val far = task(ints("a", "b"), Ask.Find(List("a", "b")), "|a - b| = 2 and a + b = 10 and a < b")
    assert(play(far, Move.Claim("a = 4 and b = 6")).outcome.solved)
    def doubts(quote: String, says: String) =
      Reading.doubts(Task("", ints("a", "b", "r"), List(Given(quote, says)), Ask.Find(List("a", "b", "r")))).length
    val plus = "The product plus 1 times the square of the first is divided by 8"
    assertEquals(doubts(plus, "r = (a*b + 1 + a^2) mod 8"), 1)
    assertEquals(doubts(plus, "r = (a*b + a^2) mod 8"), 0)
    assertEquals(doubts(plus, "r = (a*b + 1*a^2) mod 8"), 0)
    assertEquals(doubts("is 3 times the other and 3 more", "a = 3*b + 3"), 0)
    assertEquals(doubts("one between them", "(a - b = 2 -> b = a - 2) and (b - a = 2 -> a = b - 2)"), 1)
    assertEquals(doubts("with tea, salt", "a > 0 -> b >= 2"), 0)

  test("a remainder of a product: by the remainders of its unknowns"):
    val t = task(ints("a", "b", "r"), Ask.Find(List("r")), "a mod 11 = 3", "b mod 12 = 6", "r = (a*b + a^2) mod 9")
    play(t, Move.Claim("r = 0 or r = 1 or r = 4 or r = 7")).outcome match
      case Outcome.Determined(Answer.Values(_, es, _, _)) => assertEquals(es.length, 4)
      case o => fail(o.toString)

  test("money made of whole chests is whole; a half is not"):
    val us = List(Unknown("t", "", true), Unknown("e", "", false), Unknown("h", "", false))
    val gs = List("e = 23*t + 4", "h = t/2").map(Given("", _))
    assertEquals(Reading.whole(us, gs).map(_.integer), List(true, true, false))

  test("the first step, where the search has found the answer: made without the proposer, judged as any"):
    def alone(t: Task) = Steps.of(t).fold(sys.error, identity)
      .solve(_ => (Move.Drop, ""), 1, plain = true)
    val t = task(ints("a", "b"), Ask.Find(List("a", "b")), "a + b = 12", "a*b = 35", "a < b")
    assert(alone(t).outcome.solved)
    val most = task(ints("a", "b"), Ask.Max("5*a + 4*b"), "6*a + 5*b <= 47", "a >= 0; b >= 0; a <= 4")
    assertEquals(
      alone(most).outcome match
        case Outcome.Determined(Answer.Values(a, _, _, _)) => a
        case o => o.toString,
      "5*a + 4*b <= 38")

  test("values one by one: a chain of equations, unknowns of few values; as the model wrote them, in one step"):
    def alone(t: Task) = Steps.of(t).fold(sys.error, identity).solve(_ => (Move.Drop, ""), 1, plain = true).outcome
    def one(t: Task, says: String) = alone(t) match
      case Outcome.Determined(Answer.Values(a, _, _, proof)) =>
        assertEquals(a.filterNot("()".contains(_)), says)
        assert(Certificate.checkAlone(Certificate.of(proof)).isRight)
      case o => fail(o.toString)
    one(
      task(
        ints("a", "b", "c", "a1", "b1", "c1", "a2", "b2", "c2", "a3", "b3", "c3", "a4", "b4", "c4", "a5", "b5", "c5"),
        Ask.Find(List("a", "b", "c")),
        "a1 = a - a/4 - 2 and b1 = b + a/4 + 2 and c1 = c",
        "a2 = a1 and b2 = b1 + c1/3 + 5 and c2 = c1 - c1/3 - 5",
        "a3 = a2 + b2/4 + 4 and b3 = b2 - b2/4 - 4 and c3 = c2",
        "a4 = a3 + b3/2 + 6 and b4 = b3 - b3/2 - 6 and c4 = c3",
        "a5 = a4 - a4/2 - 2 and b5 = b4 + a4/2 + 2 and c5 = c4",
        "a5 = 88 and b5 = 165 and c5 = 89",
        "a >= 0 and b >= 0 and c >= 0",
        "a mod 4 = 0; c1 mod 3 = 0; b2 mod 4 = 0; b3 mod 2 = 0; a4 mod 2 = 0"
      ),
      "a = 52 and b = 149 and c = 141"
    )
    one(
      task(
        ints("a", "b", "c", "d", "e"),
        Ask.Find(List("a", "b", "c", "d", "e")),
        "0 <= a <= 1 and 0 <= b <= 1 and 0 <= c <= 1 and 0 <= d <= 1 and 0 <= e <= 1",
        "(a = 1 -> d = e) and (a = 0 -> d != e)",
        "(b = 1 -> (5 - (a + b + c + d + e)) = 2) and (b = 0 -> (5 - (a + b + c + d + e)) != 2)",
        "(c = 1 -> (e = 1 -> a = 0)) and (c = 0 -> not(e = 1 -> a = 0))",
        "(d = 1 -> (5 - (a + b + c + d + e)) = 3) and (d = 0 -> (5 - (a + b + c + d + e)) != 3)",
        "(e = 1 -> (d = 1 -> a = 0)) and (e = 0 -> not(d = 1 -> a = 0))"
      ),
      "a = 0 and b = 1 and c = 1 and d = 0 and e = 1"
    )
    val six = List("a", "b", "c", "d", "e", "f")
    alone(task(
      ints(six*),
      Ask.Find(six),
      six.map(x => s"1 <= $x <= 6").mkString(" and "),
      six.combinations(2).map(p => s"${p(0)} != ${p(1)}").mkString(" and "),
      "abs(c - f) = 2",
      "c < f",
      "e + f = 10",
      "not ((b < f and f < c) or (c < f and f < b))"
    )) match
      case Outcome.Determined(Answer.Values(_, es, _, _)) => assertEquals(es.length, 4)
      case o => fail(o.toString)

  test("values one by one, against going through them all: nothing false is proved, little is missed"):
    val rnd = scala.util.Random(11)
    var proved, missed, refused = 0
    for _ <- 1 to 150 do
      def c = rnd.between(-3, 4)
      def atom = s"$c*x + $c*y + $c*z ${Seq("=", "<=", "!=")(rnd.nextInt(3))} ${rnd.between(-6, 7)}"
      val st = Statement(List("x", "y", "z"), Sort.Int)
      val known = List("0 <= x <= 3", "0 <= y <= 3", "0 <= z <= 3", atom, s"$atom or $atom", s"(x + y) mod 3 = $c")
        .flatMap(s => st.read(s).toOption)
      val goal = st.read(s"$atom or $atom").toOption.get
      val look = Examples(st.variables, st.variables.toSet, st.definitions)
      val follows = (for x <- 0 to 3; y <- 0 to 3; z <- 0 to 3 yield
        val m = look.remainders(st.variables.zip(List(x, y, z).map(Rat(_))).toMap)
        !known.forall(look.truth(_, m).contains(true)) || look.truth(goal, m).contains(true)).forall(identity)
      val j = Judge(Kernel(Theory.empty))
      val from = known ++ st.definitions.flatMap(_.says)
      Tree(j, st.variables, st.variables.toSet, st.definitions).prove(goal, from.map(j.assume)) match
        case Some(Found.Against(m)) =>
          assert(!follows); assert(from.forall(look.truth(_, m).contains(true)) && look.truth(goal, m).contains(false))
          refused += 1
        case Some(Found.Proved(t)) =>
          assert(follows, s"proved and false: $known |- $goal"); assertEquals(t.concl, goal)
          assert(t.hyps.subsetOf(from.toSet)); proved += 1
        case None => missed += 1
    println(s"tree: proved $proved, an example against $refused, neither $missed")
    assert(proved > 20, proved); assert(missed <= 3, missed)

  test("no answer is possible: another route must find none either; asked only then"):
    def end(t: Task, reply: => String) = Steps.of(t).fold(sys.error, identity)
      .solve(_ => (Move.Drop, ""), 1, freely = () => Solver.freely(reply))
    val none = task(ints("x"), Ask.Find(List("x")), "x > 3", "x < 2")
    assert(end(none, "so none.\nANSWERS: [ ]").outcome.isInstanceOf[Outcome.Contradictory])
    val doubted = end(none, "ANSWERS: [[7]]")
    doubted.outcome match
      case Outcome.Open(Doubt.Freely(other), Outcome.Contradictory(_, _)) => assertEquals(other, "[[7]]")
      case o => fail(o.toString)
    assert(!Solver.proved(Right(doubted)))
    assert(end(task(ints("x"), Ask.Find(List("x")), "x = 3"), sys.error("not asked")).outcome.solved)

  test("open: the other reading, and an example of what it allows beside the answer"):
    val t = task(ints("x"), Ask.Find(List("x")), "x > 3", "x < 5")
    play(t.copy(others = List(List(Given("", "x > 3"), Given("", "x <= 5")))), Move.Answer("x = 4")).outcome match
      case Outcome.Open(Doubt.Read(c, other), end) =>
        assertEquals(c, "x < 5"); assertEquals(other, Some("x = 5")); assert(end.solved)
      case o => fail(o.toString)

  test("of any amounts the best is at a corner, whatever its fractions"):
    val t = task(reals("r", "g", "b"), Ask.Max("11*r + 7*g + 13*b"),
      "2*r + 7*g + 5*b <= 42; 9*r + 2*g + 8*b <= 78; 2*r + 3*g + 4*b <= 69", "r >= 0; g >= 0; b >= 0")
    play(t, Move.Claim("11*r + 7*g + 13*b <= 120")).outcome match
      case Outcome.Determined(Answer.Values(_, List(e), _, _)) => assert(e.contains("r = 54/29"), e)
      case o => fail(o.toString)
    // whole chests, a rule with "or": the best is not found by going up from any example
    val whole = task(ints("a", "b", "c", "d", "e"), Ask.Max("e"),
      "13*a + 4*b + 11*c + 10*d <= 84; 9*a + 6*b + 12*c + 4*d <= 89; a + b + c + d <= 10",
      "a >= 0; b >= 0; c >= 0; d >= 0", "a > 0 -> d >= 2", "e = 32*a + 12*b + 26*c + 22*d")
    assert(play(whole, Move.Claim("e <= 208")).outcome.solved)
    // better without end: no best is shown
    val free = task(reals("r", "g"), Ask.Max("r + g"), "r <= 5; g >= 0")
    assert(!play(free, Move.Claim("r + g <= 5")).outcome.solved)

  test("rationals: exact, a third is a third"):
    val r = play(
      Task("", List(Unknown("x", "", false)), List(Given("", "x/2 + x = 0.5")), Ask.Find(List("x"))),
      Move.Answer("3*x = 1")
    )
    r.outcome match
      case Outcome.Determined(Answer.Values(_, es, _, _)) => assertEquals(es, List("x = 1/3"))
      case o => fail(o.toString)

  test("a reading tested on worlds: a slip of the formula shows in a small case the words can judge"):
    val six = "1 <= f <= 6 and 1 <= e <= 6 and 1 <= d <= 6 and f != e and e != d and f != d"
    def worlds(says: String) =
      val at = Given("Eve finished not between Finn and Dan", says)
      Worlds.of(Task("", ints("f", "e", "d"), List(Given("", six), at), Ask.Find(Nil)), at)
    def truth(w: Worlds.World) =
      val m = w.values.toMap
      def less(a: String, b: String) = m(a).compare(m(b)) < 0
      !(less("f", "e") && less("e", "d") || less("d", "e") && less("e", "f"))
    // as it was written once, and led to a wrong answer: "between, or before both"
    assert(worlds("(f < e -> e < d) and (d < e -> e < f)").exists(w => w.holds != truth(w)))
    val right = worlds("not between(e, f, d)")
    assert(right.forall(w => w.holds == truth(w)) && right.map(_.holds).toSet == Set(true, false), right)
    // too much said: numbers may be negative; a rule with its other half left out
    val n = Given("n leaves the remainder 9 when divided by 11", "n mod 11 = 9 and n >= 0")
    assert(Worlds.of(Task("", ints("n"), List(n), Ask.Find(Nil)), n).exists(w => !w.holds && w.values.head._2.n == -2))
    val b = Given("Ben says that Ann lies", "b = 1 -> a = 0")
    val zeros = Given("", "0 <= a <= 1 and 0 <= b <= 1")
    assert(Worlds.of(Task("", ints("a", "b"), List(zeros, b), Ask.Find(Nil)), b)
      .exists(w => w.holds && w.values.forall(_._2 == Rat(0))))

  test("brackets round the sides of <->; divisible by"):
    val st = Statement(List("a", "b"), Sort.Int)
    def read(s: String) = st.read(s).fold(sys.error, identity)
    assertEquals(read("(a = 1) <-> (b = 2)"), read("a = 1 <-> b = 2"))
    assertEquals(read("a + b is divisible by 3"), read("3 | (a + b)"))

  test("what changes keeps its name: the state a step goes on from is told by the order"):
    def told(says: String*)(ask: String*) =
      val t = Task("", ints("a", "b", "c"), says.toList.map(Given("", _)), Ask.Find(ask.toList))
      try Right(Changes.told(t)) catch case e: Changes.Unclear => Left(e.getMessage)
    // Cleo gives Ann a fifth and 3 more, then a fifth and 1 more to Ben; 60, 29, 46 at the start
    val gives = told("moved(c/5 + 3, c -> a)", "moved(c/5 + 1, c -> b)", "a = 44 and b = 56 and c = 35")(
      "start(a)", "start(b)", "start(c)").fold(sys.error, identity)
    assertEquals(gives.ask, Ask.Find(List("a", "b", "c")))
    val r = Steps.of(gives).map(_.solve(_ => (Move.Drop, ""), 1, plain = true)).fold(sys.error, identity)
    r.outcome match
      case Outcome.Determined(Answer.Values(_, es, _, _)) => assertEquals(es, List("a = 29, b = 46, c = 60, a_after1 = 44, b_after1 = 56, " +
        "c_after1 = 45, c_after2 = 35"))
      case o => fail(o.toString)
    // the same said by two changes; a condition speaks of its own place; two changes of one in a row
    assertEquals(told("c := c - c/5 - 3; b >= 0", "a = 1, c = 2", "c := c - 1; c := 2*c")("now(c)", "a")
      .map(t => t.givens.map(_.says) -> t.ask), Right(List(
        "c_after1 = c - c/5 - 3 and (b >= 0)", "a = 1, c_after1 = 2",
        "c_after2 = c_after1 - 1 and c_after3 = 2*c_after2") -> Ask.Find(List("c_after3", "a"))))
    assertEquals(told("c >= 5 and c := c - 1 and c >= start(c)/2")("a").map(_.givens.map(_.says)),
      Right(List("(c >= 5) and c_after1 = c - 1 and (c_after1 >= c/2)")))
    // what cannot be told is asked back
    assert(told("c := c - 1")("c").left.exists(_.contains("start(c)")))
    assert(told("c := c - 5 and a := a + c/2")("a").left.exists(_.contains("before or after")))
    assert(told("a = 1 -> c := c - 1")("a").left.exists(_.contains("no part of")))

  test("a reading with changes, and one that names each state itself told of the same names"):
    def reply(givens: String, ask: String) =
      s"""{"unknowns": [{"name": "c", "meaning": "colours", "kind": "integer"}], "givens": [$givens],
         |"ask": {"kind": "find", "says": "$ask"}}""".stripMargin
    def g(quote: String, says: String) = s"""{"quote": "$quote", "says": "$says"}"""
    val one = reply(g("Amy had 26", "c = 26") + "," + g("steals 4", "c := c - 4") + "," + g("uses 3", "c := c - 3"),
      "now(c)")
    val two = reply(g("Amy had 26", "c = 26") + "," + g("steals 4", "c := c - 4; c := c - 3"), "find now(c)")
    val replies = Iterator(one, two)
    val asked = scala.collection.mutable.ListBuffer.empty[String]
    val t = Model((_, u, _, _) => { asked += u; replies.next() }).read("Amy had 26. Her sister steals 4. She uses 3.")
      .fold(sys.error, identity)
    assertEquals(t.ask, Ask.Find(List("c_after2")))
    assert(!asked.last.contains("_after"), asked.last)
    Steps.of(t).map(_.solve(_ => (Move.Drop, ""), 1, plain = true)).map(_.outcome) match
      case Right(Outcome.Determined(Answer.Values(_, es, _, _))) => assert(es.length == 1 && es.head.endsWith("c_after2 = 19"), es)
      case o => fail(o.toString)

  test("'how many' asks for one number: conditions that allow several are asked about, with two examples"):
    def doubted(text: String, ask: Ask, says: String*) =
      Reading.doubts(Task(text, ints("n"), says.toList.map(s => Given(s, s)), ask)).filter(_.contains("for one number"))
    val least = "There are 20 friends, 4 slices each, 8 in a pizza. How many pizzas does John need?"
    val said = doubted(least, Ask.Find(List("n")), "8*n >= 20*4")
    assert(said.length == 1 && said.head.contains("n = 10"), said)
    assertEquals(doubted(least, Ask.Min("n"), "8*n >= 20*4"), Nil)
    assertEquals(doubted(least, Ask.Find(List("n")), "8*n = 20*4"), Nil)
    val below = "A number below 1000 leaves 5 when divided by 7, 3 by 11 and 8 by 13. Which number is it?"
    val rests = List("n < 1000", "n mod 7 = 5", "n mod 11 = 3", "n mod 13 = 8")
    assertEquals(doubted(below, Ask.Find(List("n")), rests*).length, 1, "a negative number fits too")
    assertEquals(doubted(below, Ask.Find(List("n")), "n >= 0" :: rests*), Nil)
    assertEquals(doubted("What can n be?", Ask.Find(List("n")), "n*n = 9"), Nil)

  test("two readings that differ on the way and are each proved to give the same answer agree"):
    def t(ask: List[String], says: String*) =
      Task("", ints("s", "j", "k"), says.toList.map(s => Given(s, s)), Ask.Find(ask))
    val now = t(List("j"), "s = 9", "j = 2*s - 2")
    val steps = t(List("k"), "s = 9", "j = 2*s", "k = j - 2")
    assert(Reading.agree(now, steps))
    assert(!Reading.agree(now, t(List("j"), "s = 9", "j = 2*s")))
    assert(Reading.agree(t(List("s", "j"), "s = 9", "j = 1"), t(List("j", "s"), "s = 9", "j = 1")), "by their names")
    assert(!Reading.agree(t(List("j"), "j >= 1"), t(List("j"), "j >= 1")), "no answer is proved in either")
    assert(!Reading.agree(t(List("j"), "j*j = 9"), t(List("j"), "j = 3")), "one gives a value more")
    val bottles = t(List("j"), "s = 32", "8*j >= s")
    assert(Reading.agree(bottles.copy(ask = Ask.Min("j")), t(List("j"), "s = 32", "8*j = s")), "the least is the one")
    assert(!Reading.agree(bottles.copy(ask = Ask.Min("j")), t(List("j"), "s = 32", "8*j = s + 8")))
    assert(Reading.asksToo(now, Ask.Max("j")))
    assert(!Reading.asksToo(t(List("j"), "j*j = 9"), Ask.Max("j")))

  test("a step that divides by an unknown does not make it other than 0"):
    val r = play(task(ints("x", "y"), Ask.Find(List("x")), "x*y = 0", "0 <= x and x <= 1", "y >= 0"),
      Move.Claim("y/x = 0 or x = 0"), Move.Claim("x != 0"))
    assert(!verdicts(r)(1).isInstanceOf[Verdict.Proved], verdicts(r)(1))

  test("times added, each a number of things by a rate"):
    val r = play(task(ints("p", "s", "n"), Ask.Find(List("n")), "p = 6", "30 = s*10", "n = 90/p + 90/s"),
      Move.Answer("n = 45"))
    assert(r.outcome.solved, r)

  test("an unknown that is 0 or 1 stands for its statement beside ->, <-> and not, never beside and, or"):
    val st = Statement(List("a", "c", "d"), Sort.Int)
    val said = st.read("a = 1 <-> (c = 1 -> d = 0)")
    assert(said.isRight)
    assertEquals(st.read("a <-> (c -> d = 0)"), said)
    assertEquals(st.read("c -> d"), st.read("c = 1 -> d = 1"))
    assertEquals(st.read("not c"), st.read("not c = 1"))
    assertEquals(st.read("a <-> (c -> not d)"), st.read("a = 1 <-> (c = 1 -> not d = 1)"))
    List("a and d >= 3", "a or d = 1", "c -> d and a = 1", "a").foreach(s => assert(st.read(s).isLeft, s))

  test("a number said otherwise is no lost one; an answer that cannot be one is asked about"):
    def asked(text: String, says: (String, String)*) =
      Reading.doubts(Task(text, List(Unknown("p", "", false), Unknown("s", "", false)),
        says.toList.map(Given(_, _)), Ask.Find(List("p"))))
    assertEquals(asked("What is p?", "it costs $5.00" -> "s = 5", "30% off" -> "p = 0.7*s"), Nil)
    assertEquals(asked("What is p?", "it costs $5" -> "s = 5", "30% of it" -> "p = 0.4*s").length, 1)
    val more = asked("How much more does it cost?", "28" -> "s = 28", "" -> "p = 22 - s")
    assert(more.exists(_.contains("p = -6")), more)
    assertEquals(asked("How cold is it? What is p?", "28" -> "s = 28", "" -> "p = 22 - s"), Nil)
    val much = asked("What is the percentage chance?", "50%" -> "s = 50", "" -> "p = s*48")
    assert(much.exists(_.contains("p = 2400")), much)

  test("a number given to a name no other condition has is asked about whatever the question is"):
    def asked(ask: Ask, says: String*) =
      Reading.doubts(Task("", ints("n", "p", "t"), says.toList.map(s => Given(s, s)), ask))
        .filter(_.contains("used in no"))
    assertEquals(asked(Ask.Max("t"), "n = 34", "p = 23", "t <= p").length, 1)
    assertEquals(asked(Ask.Max("t"), "n = 34", "p = 23", "t + p <= n"), Nil)
    assertEquals(asked(Ask.Min("n - t"), "n = 34", "p = 23", "t <= p"), Nil)
    assertEquals(asked(Ask.Decide("t < n"), "n = 34", "p = 23", "t <= p"), Nil)

  test("the smallest that fits is what is asked, and no condition"):
    def asked(text: String, ask: Ask, says: String*) =
      val t = Task(text, ints("n"), says.toList.map(s => Given(s, s)), ask)
      (Reading.unread(t) ++ Reading.doubts(t)).filter(_.contains("no other is better"))
    val text = "Find the smallest positive integer that leaves 3 when divided by 7."
    val it = Ask.Find(List("n"))
    assertEquals(asked(text, it, "n > 0 and (n < 7 -> not n mod 7 = 3)").length, 1)
    assertEquals(asked(text, it, "n > 0 and (m < n -> not m mod 7 = 3)").length, 2, "said with the refusal too")
    assertEquals(asked(text, Ask.Min("n"), "n mod 7 = 3", "n > 0"), Nil)
    assertEquals(asked("The largest of three numbers is 5. Find the sum.", it, "n = 5"), Nil)
    assert(asked("What is the greatest number which divides 12 and 18?", it, "n = 6").head.contains("the max of n"))

  test("an answer that is a fraction no decimal is: found and proved by the search, without a step of the proposer"):
    def alone(says: String*) =
      val reals = List("a", "b").map(Unknown(_, "", false))
      Steps.of(Task("", reals, says.toList.map(s => Given(s, s)), Ask.Find(List("a")))).fold(sys.error, identity)
        .solve(_ => fail("the proposer is asked"), 1, plain = true).outcome
    alone("a + b = 30", "a = 6*b") match
      case Outcome.Determined(Answer.Values(a, List(e), _, _)) =>
        assertEquals((a, e), ("7*a = 180", "a = 180/7, b = 30/7"))
      case o => fail(o.toString)
    intercept[munit.FailException](alone("a + b = 30", "a >= 6*b"))

  test("a count less than 0 where the largest is reached is asked about"):
    def asked(ask: Ask, says: String*) =
      Reading.doubts(Task("", ints("o", "e", "a"), says.toList.map(s => Given(s, s)), ask)).filter(_.contains("a count"))
    val guests = List("o + e + a = 41", "a >= 3", "33 + 34 + 27 = o + 2*e + 3*a")
    val said = asked(Ask.Max("e"), guests*)
    assert(said.exists(_.contains("o = -9")), said)
    assertEquals(asked(Ask.Max("e"), ("o >= 0 and e >= 0" :: guests)*), Nil)
    assertEquals(asked(Ask.Find(List("e")), guests*), Nil)

  test("an answer that cannot be one, read so again, is not given"):
    val prose = "Ten cost 90. Five are sold for 40. How much money was lost?"
    def reply(says: String) =
      s"""{"unknowns": [{"name": "t", "meaning": "lost", "kind": "real"}],
         |"givens": [{"quote": "Ten cost 90", "says": "$says"}, {"quote": "Five are sold for 40", "says": ""}],
         |"ask": {"kind": "find", "says": "t"}}""".stripMargin
    val no = Model((_, _, _, _) => reply("t = 90 - 5*40")).read(prose)
    assert(no.left.exists(_.contains("t = -110")), no)
    assert(Model((_, _, _, _) => reply("t = 90 - 40 + 0*5")).read(prose).isRight)

  test("whole numbers that contradict each other where parts would fit: the quantity's kind is asked, not changed"):
    def t(kind: Boolean, says: String*) = Task("Together?", List(Unknown("t", "hours for both together", kind)),
      says.toList.map(Given("Together?", _)), Ask.Find(List("t")))
    val pipes = "t/9 + t/12 = 1"
    assertEquals(Reading.pieces(t(true, pipes)).map(_.name), List("t"))
    assertEquals(Reading.pieces(t(false, pipes)), Nil)
    assertEquals(Reading.pieces(t(true, "t/3 + t/6 = 1")), Nil)
    assertEquals(Reading.pieces(t(true, "t = 3", "t = 4")), Nil)
    def read(kind: String) =
      val reply = """{"unknowns":[{"name":"t","meaning":"hours","kind":"integer"}],"givens":[{"quote":"in 9 hours or 12",""" +
        """"says":"t/9 + t/12 = 1"}],"ask":{"kind":"find","says":"t"}}"""
      Model((_, _, shape, _) => if shape.toString.contains("measure") then s"""{"kind":"$kind"}""" else reply)
        .read("A tank is filled in 9 hours or 12. How long together?").fold(sys.error, identity)
    assertEquals(read("measure").unknowns.map(_.integer), List(false))
    assert(Steps.of(read("measure")).exists(_.solve(_ => (Move.Drop, ""), 1, plain = true).outcome.solved))
    assertEquals(read("count").unknowns.map(_.integer), List(true))

  test("a division by a sum of parts: 1/(1/a + 1/b), none of them 0"):
    def solve(sort: Boolean, says: String*) = Steps.of(Task("", List("a", "b", "t").map(Unknown(_, "", sort)),
      says.toList.map(Given("", _)), Ask.Find(List("t")))).fold(sys.error, identity)
      .solve(_ => (Move.Drop, ""), 1, plain = true).outcome
    def values(o: Outcome) = o match
      case Outcome.Determined(Answer.Values(x, _, _, _)) => x
      case o => fail(o.toString)
    for says <- List("t = 1/(1/a + 1/b)", "1/t = 1/a + 1/b", "t = 2/(2/a + 2/b)", "t/(a*b) = 1/(a + b)") do
      assertEquals(values(solve(false, "a = 4", "b = 7", says)), "11*t = 28", says)
      assertEquals(values(solve(true, "a = 3", "b = 6", says)), "t = 2", says)
    assertEquals(values(solve(true, "a = 3", "b = t", "1/(a/b) = 2")), "t = 6")
    // numbers alone, where the task has fractions
    for (says, is) <- List("t = 1/(1/4 + 1/7)" -> "11*t = 28", "t = 5*6/(5 + 6)" -> "11*t = 30",
        "t = 3/0.5" -> "t = 6", "t = 1/(0.25 - 1/2)" -> "t = -4", "t = 88/(11 - 8)" -> "3*t = 88") do
      assertEquals(values(solve(false, says)), is, says)
    assert(Statement(List("t"), Sort.Dec).read("t = 1/(2 - 2)").isLeft)
    // nothing is divided by 0, by what is within neither
    assert(solve(true, "a = 0", "b = 7", "t = 1/(1/a + 1/b)").isInstanceOf[Outcome.Contradictory])
    assert(solve(true, "a = 7", "b = -7", "t = 1/(1/a + 1/b)").isInstanceOf[Outcome.Contradictory])
    assertEquals(values(solve(true, "a = 3", "b = 6", "1/(1/a + 1/b) >= t", "t > 1")), "t = 2")
    // and where one side would not say so itself
    assert(solve(true, "a = 0", "b = 5", "t = 1", "1/(1/a + 1/b) <= t").isInstanceOf[Outcome.Contradictory])

  test("1/5 of a quantity said as x/5: the 1 is not missing; one that stands alone is"):
    def t(text: String, says: String) = Task(text, List(Unknown("d", "", false), Unknown("x", "", false)),
      List(Given(text, says)), Ask.Find(List("d")))
    for text <- List("he runs 1/5 times more", "he runs 1 / 5 more") do
      assertEquals(Reading.unread(t(text, "d = x + x/5")), Nil)
      assert(!Reading.doubts(t(text, "d = x + x/5")).exists(_.contains("no statement has")), text)
      assertEquals(Reading.unread(t(text, "d = x*(1 + 1/5)")), Nil)
    def lost(text: String, says: String) = Reading.doubts(t(text, says)).filter(_.contains("no statement has"))
    assert(lost("1 more, and 1/5 of it", "d = x/5").head.contains("has 1,"))
    assert(lost("1/5 of it", "d = x/4").head.contains("has 5,"))
    assert(lost("11/5 of it", "d = x/5").head.contains("has 11,"))

  test("one name with two values: several quantities, said while names can be added"):
    def said(says: String*) = Reading.doubts(Task("9 12", ints("t", "u"), says.toList.map(Given("9 12", _)),
      Ask.Find(List("t", "u")))).filter(_.contains("a name of its own"))
    assert(said("t = 9", "t = 12", "u = t").head.startsWith("t is said to be 9 and 12"))
    assertEquals(said("t = 9", "u = 12", "9 = t"), Nil)

  test("an outvoted reading that only left something out is no doubt; one that understood the words otherwise is"):
    def end(ask: Ask, says: String*)(other: String*) =
      def gs(of: Seq[String]) = of.toList.map(s => Given(s, s))
      Steps.of(Task(says.mkString(". "), ints("a", "b", "c"), gs(says), ask, others = List(gs(other)))).fold(sys.error, identity)
        .solve(_ => (Move.Drop, ""), 1, plain = true).outcome
    val whole = List("a + b + c = 20", "a + 2*b + 3*c = 35", "c >= 2", "a >= 0 and b >= 0")
    assert(end(Ask.Max("b"), whole*)(whole.take(1) ++ whole.drop(2)*).solved, "an equation left out")
    assert(end(Ask.Max("b"), whole*)(whole.take(3)*).solved, "and what a count is")
    assert(!end(Ask.Max("b"), whole*)("a + b + c = 20", "a + 2*b + 3*c = 35", "c >= 1", "a >= 0")
      .solved, "a bound understood otherwise")
    assert(!end(Ask.Max("b"), whole*)("a + b + c = 21", "c >= 2", "a >= 0 and b >= 0").solved, "another number")
    // what no words of the text say may be made up by those who have it
    val made = Task("a + b = 5. a*b = 6", ints("a", "b"), List(Given("a + b = 5", "a + b = 5"),
      Given("a*b = 6", "a*b = 6"), Given("", "a < b")), Ask.Find(List("a", "b")))
    def told(quote: String) =
      val gs = made.givens.init :+ made.givens.last.copy(quote = quote)
      val t = made.copy(text = "a + b = 5. a*b = 6. a is less", givens = gs, others = List(gs.init))
      play(t, Move.Answer("a = 2 and b = 3")).outcome
    assert(!told("").solved && !told("b is more").solved, "made up")
    assert(told("a is less").solved, "words of the text")
    // the oven of 450 that heats to 468: one reading says nothing of the setting asked for, the others the wrong thing
    val oven = List("a = 468", "p = (a - 450)/450 and p = (t - r)/r", "r = 520")
    def set(more: String) = (oven :+ "t = s*(1 + p)").map(s => Given(s, s)) -> (oven ++ List(more).filter(_.nonEmpty))
      .map(s => Given(s, s))
    for more <- List("", "s >= 0") do
      val (gs, less) = set(more)
      val t = Task(gs.map(_.says).mkString(". "), List("s", "a", "r", "t", "p").map(Unknown(_, "", false)), gs,
        Ask.Find(List("s")), others = List(less))
      val o = Steps.of(t).fold(sys.error, identity).solve(_ => (Move.Drop, ""), 1, plain = true).outcome
      assert(o.isInstanceOf[Outcome.Open], more)
    val liar = "(a = 1 -> b = 0) and (a = 0 -> b != 0)"
    val one = "0 <= a and a <= 1"
    assert(end(Ask.Find(List("a")), liar, "b = 0", one)("a = 1 -> b = 0", "b = 0", one).solved, "one side of it")
    assert(!end(Ask.Find(List("a")), "a = 0")("a <= 5").solved, "p <= 0.5 for p = 0")
    assert(end(Ask.Find(List("a")), "a = 0 and b = 1", "a + b = 2")("a = 0 and b = 1").isInstanceOf[Outcome.Open],
      "all follows from a contradiction")

  test("a quantity that is itself and more: a change under one name is asked about"):
    def asked(says: String) =
      Reading.doubts(Task("", ints("a", "b"), List(Given("", says)), Ask.Prove("a = a"))).filter(_.contains("falls out"))
    assertEquals(asked("b = 3 and a = a + (b/2 + 4)").length, 1)
    assertEquals(asked("a = a + 5").length, 1)
    assertEquals(asked("a = 2*a - 3") ++ asked("a*a = a") ++ asked("a = b + 5"), Nil)
    // it does not fall out here: a would be -12, and the task was told to have no answer
    def unmet(says: String) = Reading.doubts(Task("", ints("a", "b"), List(Given("", says)), Ask.Prove("a = a")))
      .filter(_.contains("no amounts"))
    assertEquals(unmet("a = a - a/2 - 6 and 2 | a").length, 1)
    assertEquals(unmet("a = a/2 - b - 3").length, 1)
    assertEquals(List("a = 2*a - 3", "a = a/2 + 6", "a = a - a/3 - b", "a*a = a + 6", "a = b - 5").flatMap(unmet), Nil)

  test("conditions that contradict each other: the fewest that do are asked about while names can be added"):
    def asked(says: String*) =
      Reading.clash(Task("", ints("a", "a1", "b"), says.map(Given("", _)).toList, Ask.Prove("a = a")))
    val one = asked("b >= 0", "a1 = a", "b = 3", "a = a1 - b", "a = 48")
    assertEquals(one.length, 1)
    assert(one.head.contains("\"a1 = a\", \"b = 3\", \"a = a1 - b\". Is"), one.head)
    assertEquals(asked("b >= 0", "b = 3", "a = a1 - b", "a = 48"), Nil)
    // in whole numbers alone: whether a part of it is possible is asked apart
    assertEquals(asked("b = 7", "36 = b*a"), Nil)

  test("a settled reading that only left out what does not fit is not settled"):
    val t = Task("", ints("s", "a", "b"), Nil, Ask.Find(List("b")))
    def gs(says: String*) = says.map(Given("", _)).toList
    val all = gs("s = 30 and s = a + b", "a = 12", "b = 2*a")
    assert(Reading.within(t, gs("s = 30", "a = 12", "b = 2*a"), all))
    assert(!Reading.within(t, all, all) && !Reading.within(t, gs("s = 30", "a = 13"), all))

  test("an age less than 0 cannot be the answer"):
    def asked(q: String) = Reading.beyond(Task(q, ints("t", "s"),
      List(Given("", "t = 4*s"), Given("", "t + 10 = 5*(s + 10)")), Ask.Find(List("t"))))
    assertEquals(asked("How old is Tom now?").length, 1)
    assertEquals(asked("What is t?"), Nil)

  test("names and words beside each other: 2c is twice c, the longest name, the words before what is measured"):
    val changed = Changes.told(Task("", ints("c", "t"), List(Given("", "c := c - 4"), Given("", "t = 2c + 3*c")),
      Ask.Find(List("t"))))
    assertEquals(changed.givens.last.says, "t = 2c_after1 + 3*c_after1")
    val names = List("a", "ab", "s", "start(a)")
    assertEquals(Model.named("find ab, a and s", names), List("ab", "a", "s"))
    assertEquals(Model.named("s, a condition s = a + ab", names), List("s"))
    assertEquals(Model.named("start(a), s", names), List("start(a)", "s"))
    assertEquals(Model.named("s where s is their sum", names), List("s"))
    assertEquals(Model.expression("the largest value of (a + s)"), "(a + s)")
    assertEquals(Model.expression("max (a, s)"), "max (a, s)")
    assertEquals(Model.expression("the expression max(a, s)"), "max(a, s)")

  test("small things a reading was lost for: 9,300, a question that is a sum, an empty reply, a <-> q"):
    val hike = Task("She will hike 9,300 miles.", ints("t"), List(Given("hike 9,300 miles", "t = 9300")),
      Ask.Find(List("t")))
    assertEquals(Reading.faults(hike) ++ Reading.doubts(hike), Nil)
    val names = """{"name": "b", "meaning": "", "kind": "integer"}, {"name": "j", "meaning": "", "kind": "integer"}"""
    val empty = """{"unknowns": [], "givens": [], "ask": {"kind": "find", "says": "b"}}"""
    val sum = s"""{"unknowns": [$names], "givens": [{"quote": "12 birds", "says": "b = 12"},
      {"quote": "4 left", "says": "b := b - 4"}, {"quote": "20 came", "says": "j = 20"}],
      "ask": {"kind": "find", "says": "now(b) + now(j)"}}"""
    val replies = Iterator(empty, sum, sum)
    val asked = scala.collection.mutable.ListBuffer.empty[(String, Double)]
    val t = Model((_, u, _, free) => { asked += u -> free; replies.next() })
      .read("There were 12 birds, 4 left, 20 came. How many are there?").fold(sys.error, identity)
    assertEquals(asked.map(_._2).toList, List(0.0, 0.7, 0.0))
    assert(!asked(1)._1.contains("[]"), asked(1)._1)
    Steps.of(t).map(_.solve(_ => (Move.Drop, ""), 1, plain = true)).map(_.outcome) match
      case Right(Outcome.Determined(Answer.Values(says, _, _, _))) => assertEquals(says, s"${Changes.asked} = 28")
      case o => fail(o.toString)
    val st = Statement(List("a", "s"), Sort.Int)
    assertEquals(st.read("a <-> (s >= 1)"), st.read("a = 1 <-> s >= 1"))
    assertEquals(st.read("(s >= 1) <-> a"), st.read("s >= 1 <-> a = 1"))
    assert(st.read("a and s = 1").isLeft)

  test("groups that overlap: possible just when somebody can be put into them so"):
    val names = List("p", "q", "r", "one", "two", "three")
    val st = Statement(names, Sort.Int)
    val f = st.read("groups(p, q, r; one, two, three)").fold(sys.error, identity)
    val look = Examples(st.variables, st.variables.toSet)
    // by hand: how many are in each of the seven parts
    val parts = (1 to 7).toList
    def all(n: Int, of: List[Int]): List[Map[Int, Int]] = of match
      case Nil => List(Map.empty)
      case x :: rest => (0 to n).toList.flatMap(k => all(n - k, rest).map(_ + (x -> k)))
    val real = all(4, parts).map(m =>
      List(1, 2, 4).map(b => parts.filter(x => (x & b) != 0).map(m).sum) ++
        (1 to 3).map(k => parts.filter(x => Integer.bitCount(x) == k).map(m).sum)).toSet
    var so = 0
    for p <- 0 to 4; q <- 0 to 4; r <- 0 to 4; one <- -1 to 4; two <- 0 to 4; three <- 0 to 4
        if one + two + three <= 4 do
      val v = List(p, q, r, one, two, three)
      val said = look.truth(f, st.variables.zip(v.map(Rat(_))).toMap).contains(true)
      if said then so += 1
      assertEquals(said, real(v), v.toString)
    assertEquals(so, real.size)

  test("the bench's own answers for groups that overlap: as the notion has them"):
    val names = List("e", "one", "three")
    val st = Statement(names, Sort.Int)
    for (n, a, b, c, d) <- List((32, 31, 20, 26, 3), (34, 33, 11, 26, 4), (31, 30, 23, 29, 4), (28, 19, 14, 25, 3)) do
      val f = st.read(s"groups($a, $b, $c; one, e, three) and one + e + three = $n and three >= $d")
        .fold(sys.error, identity)
      val look = Examples(st.variables, st.variables.toSet)
      val fits = for e <- 0 to n; three <- d to n - e
        if look.truth(f, st.variables.zip(List(e, n - e - three, three).map(Rat(_))).toMap).contains(true) yield e
      assertEquals(Harder.twos(n, a, b, c, d).toSet, fits.toSet, s"$n $a $b $c $d")

  test("conditions of the same words are tested as one, within what each unknown can be"):
    val t = Task("", ints("p", "a", "b", "k"), List(Given("21 speak Polish", "p = 21"), Given("Ann lies", "a = b"),
      Given("each 0 or 1", "k = 0 or k = 1"), Given("21 speak Polish.", "p = a + b"), Given("at most Ann", "k <= a")),
      Ask.Find(Nil))
    assertEquals(Worlds.together(t).map(_.says), List("a = b", "k = 0 or k = 1", "p = 21; p = a + b", "k <= a"))
    val ws = Worlds.of(t, t.givens.last)
    assert(ws.nonEmpty && ws.forall(_.values.toMap.apply("k").n <= 1), ws)

  test("the model as a judge of cases: the words, not the condition; what it leaves out is unknown"):
    val at = Given("Ann is older", "a > b")
    val t = Task("Ann is older than Ben.", ints("a", "b"), List(at), Ask.Find(Nil))
    var asked = ""
    val model = Model((_, _, _, _) => "", short = (_, user) =>
      { asked = user; "**1**: 5 > 3 -> **yes**\n2: Ben is not told -> unknown\nCase 4: 1 > 0 -> no" })
    val ws = List(List("a" -> Rat(5), "b" -> Rat(3)), List("a" -> Rat(1)), List("b" -> Rat(1)))
      .map(Worlds.World(_, true))
    assertEquals(model.judged(t, at, ws), List(Some(true), None, None))
    assert(asked.contains("CASE 1: a = 5, b = 3") && !asked.contains("a > b"), asked)

  test("notions: each means what its words say, in every case"):
    val names = List("x", "y", "z")
    def same(notion: String, by: (Int, Int, Int) => Boolean) =
      val st = Statement(names, Sort.Int)
      val f = st.read(notion).fold(sys.error, identity)
      val look = Examples(st.variables, st.variables.toSet, st.definitions)
      for x <- 0 to 3; y <- 0 to 3; z <- 0 to 3 do
        val m = st.variables.zip(List(x, y, z).map(Rat(_))).toMap
        assertEquals(look.truth(f, look.remainders(m)), Some(by(x, y, z)), s"$notion at $x, $y, $z")
    same("between(y, x, z)", (x, y, z) => x < y && y < z || z < y && y < x)
    same("not between(y, x + 1, z/2)", (x, y, z) => !(x + 1 < y && 2 * y < z || z < 2 * y && y < x + 1))
    same("distinct(x, y, z)", (x, y, z) => Set(x, y, z).size == 3)
    same("exactly 2 of (x = 1, y = 1, z = 1)", (x, y, z) => List(x, y, z).count(_ == 1) == 2)
    same("exactly 0 of (x = 1, y = 1)", (x, y, _) => x != 1 && y != 1)
    same("at least 2 of (x > 1, (y = 1, z = 1), z = 1 or y = 2)", (x, y, z) =>
      List(x > 1, y == 1 && z == 1, z == 1 || y == 2).count(identity) >= 2)
    same("at most 1 of (x = 1, y = 1, z = 1)", (x, y, z) => List(x, y, z).count(_ == 1) <= 1)
    same("x = 1 <-> exactly 1 of (y = 1, z = 1)", (x, y, z) => (x == 1) == ((y == 1) != (z == 1)))
    same("z = 1 <-> (x = 1 -> y = 0)", (x, y, z) => (z == 1) == (x != 1 || y == 0))
    // a task may have such a name itself; a list wants its brackets
    assert(Statement(List("between", "at"), Sort.Int).read("between + at = 3").isRight)
    assert(Statement(names, Sort.Int).read("exactly 2 of x = 1").isLeft)
    assert(Statement(names, Sort.Int).read("x = 1 <-> y = 1 <-> z = 1").isLeft)

  test("an answer that follows from the other reading too: the names on the way to it given otherwise"):
    val gs = List("a1 = a + 5", "a2 = 2*a1", "a2 = 30").map(Given("", _))
    val other = List("a1 = a + 5", "a3 = 2*a1", "a3 = 30").map(Given("", _))
    val t = Task("", ints("a", "a1", "a2", "a3"), gs, Ask.Find(List("a")), List(other))
    assert(play(t, Move.Answer("a = 10")).outcome.solved)
    val apart = t.copy(others = List(other.init :+ Given("", "a3 = 40")))
    assert(play(apart, Move.Answer("a = 10")).outcome.isInstanceOf[Outcome.Open])

  test("the reason a statement is not read: the one met farthest on, in brackets too"):
    val st = Statement(List("c"), Sort.Int)
    assert(st.read("(c = 1 -> s = 2) and (c = 0 -> s != 2)").left.exists(_.contains("'s' is not one of the unknowns")))
    assert(st.read("(c + 1)*2 = 4").isRight && st.read("((c + 1)*2 = 4)").isRight)

  test("a quote that is not of the text: asked for again, and let be the last time"):
    val reply = """{"unknowns": [{"name": "x", "meaning": "", "kind": "integer"}],
      "givens": [{"quote": "x is 3", "says": "x = 3"}, {"quote": "(implied)", "says": "x >= 0"}],
      "ask": {"kind": "find", "says": "x"}}"""
    var asked = 0
    val model = Model((_, _, _, _) => { asked += 1; reply })
    assertEquals(model.read("x is 3").map(_.givens.length), Right(2))
    assert(asked > 2, asked)

  test("the engines are a list: the first that finds something, each question with its own kind of answer"):
    val st = Statement(List("x", "y"), Sort.Dec)
    def f(s: String) = st.read(s).toOption.get
    val facts = List("2*x + 3*y <= 7", "3*x + 2*y <= 7", "x >= 0", "y >= 0").map(f)
    val of = st.readTerm("x + y").toOption.get
    val look = Examples(st.variables, Set.empty)
    // the corner x = y = 7/5 at once; by climbing from example to example, close to it at the most
    val corners = Corners(st.variables, Set.empty, look)
    val best = Question.Best(of, larger = true, facts)
    assertEquals(Engines(List(corners, Climb(look))).find(best).flatMap(look.value(of, _)), Some(Rat(14, 5)))
    val climbed = Engines(List(look, Climb(look))).find(best).flatMap(look.value(of, _))
    assert(climbed.exists(n => n.compare(Rat(2)) >= 0 && n.compare(Rat(14, 5)) <= 0), climbed)
    // no engine for it: nothing found, and nothing said
    assertEquals(Engines(List(look)).find(Question.Roots(List(f("x*x = 2")))), None)
    assert(Engines(List(look, Real(st.variables.take(1)))).find(Question.Roots(List(f("x*x = 2")))).isDefined)
    // better by so much: a fraction cleared
    assertEquals(look.truth(Engines.beyond(of, larger = true, Rat(14, 5), 1), Map(st.variables(0) -> Rat(19, 5),
      st.variables(1) -> Rat(0))), Some(true))

  test("the judge against brute force: nothing false is ever proved"):
    val rnd = scala.util.Random(7)
    var proved, refuted, open = 0
    for _ <- 1 to 300 do
      def c = rnd.between(-4, 5); def term = s"$c*x + $c*y"
      def cmp = Seq("=", "<=", "!=", "<")(rnd.nextInt(4))
      def atom = s"$term $cmp ${rnd.between(-9, 10)}"
      val st = Statement(List("x", "y"), Sort.Int)
      val known = List(s"-4 <= x <= 4", "-4 <= y <= 4", atom, s"$atom or $atom").map(st.read(_).toOption.get)
      val goal = st.read(if rnd.nextBoolean() then atom else s"$atom or $atom").toOption.get
      val ex = Examples(st.variables, st.variables.toSet)
      val truths =
        for
          x <- -4 to 4; y <- -4 to 4; m = st.variables.zip(List(Rat(x), Rat(y))).toMap
          if known.forall(ex.truth(_, m).contains(true))
        yield ex.truth(goal, m).contains(true)
      val follows = truths.forall(identity)
      val j = Judge(Kernel(Theory.empty))
      Engines.of(j, st.variables, st.variables.toSet, Nil).follows(goal, known.map(j.assume)) match
        case Some(t) =>
          assert(follows, s"proved and false: $known |- $goal"); assertEquals(t.concl, goal)
          assert(t.hyps.subsetOf(known.toSet), t.hyps); proved += 1
        case None => if follows then open += 1 else refuted += 1
    println(s"proved $proved, does not follow $refuted, follows and not found $open")
    assert(proved > 20); assert(open <= 15, open)
