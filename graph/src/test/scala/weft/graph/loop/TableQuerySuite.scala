package weft.graph.loop

class TableQuerySuite extends munit.FunSuite:
  // s12b groupby-L3: the total of C in the region with the largest total (of all products) is 293, South's
  private val data = List(("South", "B", 83), ("East", "C", 118), ("South", "A", 50), ("South", "B", 180),
    ("South", "A", 21), ("North", "A", 117), ("East", "B", 32), ("North", "B", 166), ("North", "C", 82), ("West", "B", 107),
    ("South", "B", 85), ("North", "C", 32), ("West", "B", 133), ("South", "B", 169), ("West", "C", 198), ("South", "C", 149),
    ("East", "A", 157), ("East", "C", 45), ("East", "C", 91), ("West", "B", 102), ("South", "C", 105), ("South", "C", 39),
    ("East", "B", 56), ("North", "C", 107), ("West", "C", 185), ("East", "A", 159))
  private val table = Table(List(Column("region"), Column("product"), Column("amount", Ty.Int)),
    data.map((r, p, a) => List(Val.VText(r), Val.VText(p), Val.VInt(a))),
    Ask("What is the total amount of product C in the region with the largest total?", AskKind.Typed(Ty.Int)))

  private val right = List(
    "totals = {}",
    "for r in records:",
    "    totals[r['region']] = totals.get(r['region'], 0) + r['amount']",
    "top = max(totals, key=lambda k: totals[k])",
    "answer = sum(a for (g, p, a) in rows if g == top and p == 'C')")
  private val misread = List(
    "c = {}",
    "for g, p, a in rows:",
    "    if p == 'C':",
    "        c[g] = c.get(g, 0) + a",
    "answer = max(c.values())")

  test("a query over the rows runs exactly; the reading is the code's (groupby-L3: 293, the misreading 383)"):
    assertEquals(TableQuery.run(table, right), Right(Val.VInt(293)))
    assertEquals(TableQuery.run(table, misread), Right(Val.VInt(383)))

  test("the queries tq3 logged: a row by column name, several statements on a line"):
    val byName = "answer = max({r['region']: sum(row['amount'] for row in rows if row['region'] == r['region'] and " +
      "row['product'] == 'C') for r in records if r['product'] == 'C'}.values())"
    assertEquals(TableQuery.run(table, List(byName)), Right(Val.VInt(383)))
    val oneLine = "from collections import defaultdict; totals = defaultdict(int); " +
      "[totals.update({r[0]: totals[r[0]] + r[2]}) for r in rows]; answer = max(totals, key=totals.get)"
    assertEquals(TableQuery.run(table.copy(ask = Ask("which region", AskKind.Typed(Ty.Text))), List(oneLine)),
      Right(Val.VText("South")))

  test("a query that never sets answer, or fails, is no answer"):
    assert(TableQuery.run(table, List("x = len(rows)")).isLeft)
    assert(TableQuery.run(table, List("answer = rows[99][0]")).isLeft)

  // the same readings written another way (a model writes each query twice)
  private val rightAgain = List("t = {}", "for g, p, a in rows:", "    t[g] = t.get(g, 0) + a",
    "best = max(t.items(), key=lambda kv: kv[1])[0]", "s = 0", "for g, p, a in rows:",
    "    if g == best and p == 'C':", "        s += a", "answer = s")
  private val misreadAgain =
    List("answer = max(sum(a for g2, p, a in rows if g2 == g and p == 'C') for g, _, _ in rows)")

  test("a table's hypotheses are its queries, each with its reading and code in the claim"):
    def lines(xs: List[String]) = xs.map(s => "\"" + s.replace("'", "\\u0027") + "\"").mkString("[", ",", "]")
    def one(reading: String, python: List[String], again: List[String]) =
      s"""{"reading":"$reading","python":${lines(python)},"again":${lines(again)}}"""
    def answers(xs: String*) = xs.mkString("""{"answers":[""", ",", "]}")
    val reply = answers(one("C in the region with the largest overall total", right, rightAgain),
      one("the largest regional total of C", misread, misreadAgain))
    def host(reply: String, choices: String*) =
      val it = Iterator(reply +: choices*)
      new ChatHost((_, _, _) => (it.next(), 1))
    // the readings differ (293, 383): the question's words choose, and the other reading is said in the claim
    // asked twice, the second time reversed: the same reading chosen both times (1, then 2 of the reversed list)
    def pick(i: Int) = s"""{"because":"'the largest total' is not narrowed to C","reading":$i}"""
    val hs = host(reply, pick(1), pick(2)).hypothesise(table)
    assertEquals(hs.flatMap(_.expects), List(Val.VInt(293)))
    assert(hs.head.claim.contains("largest overall total") && hs.head.claim.contains("top = max"), hs.head.claim)
    assert(hs.head.claim.contains("gives 383"), hs.head.claim)
    // the words do not decide: no hypothesis, a refusal rather than a guess
    assertEquals(host(reply, pick(0), pick(0)).hypothesise(table), Nil)
    // a choice that follows the order (the first both times) is none (tq9 groupby-L3-s12: the misreading listed first)
    assertEquals(host(reply, pick(1), pick(1)).hypothesise(table), Nil)
    // readings that agree are one answer, no choice asked
    val same = answers(one("a", right, rightAgain), one("b", right, List("answer = 293")))
    assertEquals(host(same).hypothesise(table).flatMap(_.expects), List(Val.VInt(293)))
    // a reading whose two queries disagree (tq6 s22: max over a dict's KEYS, a name, not the largest total): a refusal
    val keys = List("t = {}", "for g, p, a in rows:", "    t[g] = t.get(g, 0) + a",
      "answer = sum(a for g, p, a in rows if g == max(t.keys()) and p == 'C')")
    val buggy = answers(one("C in the region with the largest total", keys, rightAgain),
      one("the largest regional total of C", misread, misreadAgain))
    assertEquals(host(buggy).hypothesise(table), Nil)
    // the reading taken was refuted: `again` offers the reading computed and not taken, asking the model nothing
    // (tq8 groupby-L3-s21: the right reading was already computed, and the model was amended instead)
    val h = host(reply, pick(2), pick(1))
    val taken = h.hypothesise(table)
    assertEquals(taken.flatMap(_.expects), List(Val.VInt(383)))
    val more = h.again(table, taken.map(_ -> "the largest total is not narrowed to C"))
    assertEquals(more.flatMap(_.expects), List(Val.VInt(293)))
    assert(more.head.claim.contains("refuted: the largest total"), more.head.claim)
    // nothing untaken (the two readings agreed on the misreading): the queries are written again, told why
    var told = ""
    val misreadTwice = answers(one("a", misread, misreadAgain), one("b", misreadAgain, misread))
    val replies = Iterator(misreadTwice, reply, pick(1), pick(2))
    val h2 = new ChatHost((_, u, _) => { val r = replies.next(); if r eq reply then told = u; (r, 1) })
    val first = h2.hypothesise(table)
    assertEquals(first.flatMap(_.expects), List(Val.VInt(383)))
    val fixed = h2.again(table, first.map(_ -> "the largest total is every product's"))
    assertEquals(fixed.flatMap(_.expects), List(Val.VInt(293)))
    assert(told.contains("EARLIER QUERIES WERE REFUTED") && told.contains("every product's"), told)
    // a version that fails is no evidence against the other: the one that runs counts (tq7: a missing parenthesis)
    val broken = answers(one("C in the region with the largest overall total", right, List("answer = sum(")),
      one("the same", rightAgain, right))
    assertEquals(host(broken).hypothesise(table).flatMap(_.expects), List(Val.VInt(293)))
