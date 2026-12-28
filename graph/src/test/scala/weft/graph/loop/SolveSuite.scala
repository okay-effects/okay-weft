package weft.graph.loop

class SolveSuite extends munit.FunSuite:
  test("dates: a period after and before, a weekday, the time between"):
    import java.time.LocalDate.parse
    def of(start: String, end: Option[String], n: Int, s: Span, back: Boolean, w: DateWanted, k: AskKind) =
      Solve(Dates(parse(start), end.map(parse(_)), n, s, back, w, Ask("x", k))).map(_.answer.show)
    val (date, text) = (AskKind.Typed(Ty.Date), AskKind.Typed(Ty.Text))
    assertEquals(of("2026-11-20", None, 45, Span.Days, false, DateWanted.TheDate, date), Right("2027-01-04"))
    assertEquals(of("2026-01-31", None, 1, Span.Months, false, DateWanted.TheDate, date), Right("2026-02-28"))
    assertEquals(of("2026-12-23", None, 3, Span.Workdays, false, DateWanted.TheDate, date), Right("2026-12-28"))
    assertEquals(of("2026-12-23", None, 2, Span.Weeks, true, DateWanted.TheWeekday, text), Right("Wednesday"))
    assertEquals(of("2024-02-01", Some("2024-03-01"), 0, Span.Days, false, DateWanted.TimeBetween, AskKind.Count),
      Right("29"))
    assertEquals(of("2026-01-01", Some("2026-01-17"), 0, Span.Weeks, false, DateWanted.TimeBetween, text),
      Right("2 weeks and 2 days"))
    assert(of("2026-01-01", None, 0, Span.Days, false, DateWanted.TimeBetween, AskKind.Count).isLeft)

  test("one of them lies, said by the task: it is held and decides; left out, nothing is undecided"):
    // Anna: Boris lies. Boris: Vera lies. Vera: Anna and Boris both lie.
    val says = List(Says("A", Statement.IsKnight("B", false)), Says("B", Statement.IsKnight("A", false)))
    val who = Ask("who lies", AskKind.Choice(List("A", "B", "C")))
    val three = Statements(List("A", "B", "C"), says :+ Says("C", Statement.IsKnight("A", true)), who)
    assertEquals(Solve(three.copy(liars = Some(1))).map(_.answer.show), Right("B"))
    assert(Solve(three).left.exists(_.endsWith(Solve.undecided)))
    val left = Solve(three.copy(unused = List(Unused("exactly one of them lies", "not needed"))))
    assert(left.left.exists(e => !e.endsWith(Solve.undecided) && e.contains("exactly one of them lies")), left.toString)

  private def q(s: String) = Q.parse(s).get
  private val ask = Ask("x", AskKind.Count)
  private def num(p: Problem) = Solve(p).map(_.answer.toString)

  test("what the question asks for is answered, by any of its words; what it does not name is not guessed"):
    def who(what: String) = Solve(Statements(List("A", "B"), List(Says("A", Statement.IsKnight("B", false)),
      Says("B", Statement.ExactlyKnights(2))), Ask(what, AskKind.Choice(List("A", "B"))))).map(_.answer.toString)
    assertEquals(who("Who lies?"), Right("B"))
    assertEquals(who("Who tells the truth?"), Right("A"))
    assert(who("Who is it?").isLeft)
    def key(what: String) = Solve(Hashing(7, List(10, 17, 3), ProbeRule.Linear(1), 7, Ask(what, AskKind.Count)))
      .map(_.answer.toString)
    assertEquals(key("the slot of key 17"), Right("4"))
    assertEquals(key("how many probes does key 3 take"), Right("2"))

  test("hashing: collisions probe linearly; the answer is the last key's slot"):
    assertEquals(num(Hashing(7, List(10, 17, 3), ProbeRule.Linear(1), 7, ask)), Right("5"))   // 10->3, 17->3 busy->4, 3->3,4 busy->5

  test("counting: sequences with a sum, no equal neighbours"):
    // length 3 over 1..3, sum 6, no equal neighbours: 1,2,3 permutations = 6 (2,2,2 and others with equals excluded; 1,3,2 ...)
    assertEquals(num(Counting(3, 1, 3, List(Constraint.SumIs(6), Constraint.NoEqualNeighbours), ask)), Right("6"))
    assertEquals(num(Counting(3, 1, 3, List(Constraint.Increasing(true)), ask)), Right("1"))

  test("statements: one assignment fits; a model that does not decide is refused"):
    val ok = Statements(List("A", "B"), List(Says("A", Statement.IsKnight("B", false)), Says("B", Statement.ExactlyKnights(1))), Ask("who are the knights", AskKind.Choice(List("A", "B"))))
    assertEquals(num(ok), Right("B"))
    val twice = Statements(List("A", "B"), List(Says("A", Statement.IsKnight("B", true)), Says("B", Statement.IsKnight("A", true))), ask)
    assert(Solve(twice).left.exists(_.contains("2 assignments")))
    val none = Statements(List("A", "B"), List(Says("A", Statement.IsKnight("B", false)), Says("B", Statement.IsKnight("A", true))), ask)
    assert(Solve(none).left.exists(_.contains("contradicts")))

  test("grid: free paths and with a turn limit"):
    assertEquals(num(GridPaths(3, 3, Cell(0, 0), Cell(2, 2), Nil, PathRule.Free, ask)), Right("6"))
    assertEquals(num(GridPaths(3, 3, Cell(0, 0), Cell(2, 2), Nil, PathRule.MaxTurns(1), ask)), Right("2"))
    assertEquals(num(GridPaths(3, 3, Cell(0, 0), Cell(2, 2), List(Cell(1, 1)), PathRule.Free, ask)), Right("2"))

  test("scheduling: makespan of two parallel jobs on two workers, then a join"):
    val s = Scheduling(List(Job("a", q("3 h")), Job("b", q("2 h")), Job("c", q("1 h"))), List(Prec("a", "c"), Prec("b", "c")), 2, ask)
    assertEquals(num(s), Right("4"))

  test("loan: no interest, a payment each month"):
    assertEquals(num(Loan(q("1200"), List(RateSpan(1, 0.0)), q("100"), Nil, 6, ask.copy(what = "the balance after month 6"))), Right("600"))

  test("reaction: 2 H2 + O2 -> 2 H2O, 4 g H2 and 8 g O2: H2 is limiting"):
    val r = Reaction(List(Species("H2", q("2 g/mol"), 2, Side.Reactant), Species("O2", q("32 g/mol"), 1, Side.Reactant),
      Species("H2O", q("18 g/mol"), 2, Side.Product)), List(Reagent("H2", q("4 g")), Reagent("O2", q("8 g"))), None,
      Ask("mass of water", AskKind.Quantity("g", 0.01)))
    // H2: 2 mol / 2 = 1; O2: 0.25 / 1 = 0.25 -> O2 limits; water = 0.25 * 2 * 18 = 9 g
    assertEquals(num(r), Right("9"))
    assert(Solve(r).toOption.get.facts.exists(_.contains("limiting: O2")))
    def asked(what: String, kind: AskKind) = num(r.copy(ask = Ask(what, kind)))
    assertEquals(asked("mass of water", AskKind.Quantity("kg", 0.01)), Right("0.009"))
    assertEquals(asked("amount of water", AskKind.Quantity("mmol", 0.01)), Right("500"))
    assertEquals(asked("how many moles of water", AskKind.Count), Right("0.5"))
    assertEquals(asked("how many grams of water", AskKind.Count), Right("9"))
    // what it does not compute it does not answer in grams
    assert(asked("volume of water", AskKind.Quantity("m^3", 0.01)).isLeft)
    assert(asked("how many bottles of water", AskKind.Count).isLeft)
    assert(asked("how many atoms are in the water", AskKind.Quantity("mol", 0.01)).isLeft)

  test("circuit: the bridge, by the question's words"):
    def bridge(what: String) = Circuit(List(Part("V", PartKind.Source, q("6 V"), Ends("A", "D")), Part("R1", PartKind.Resistor, q("60 ohm"), Ends("A", "B")),
      Part("R2", PartKind.Resistor, q("60 ohm"), Ends("A", "C")), Part("R3", PartKind.Resistor, q("40 ohm"), Ends("B", "D")),
      Part("R4", PartKind.Resistor, q("20 ohm"), Ends("C", "D")), Part("R5", PartKind.Resistor, q("60 ohm"), Ends("B", "C"))), "D",
      Ask(what, AskKind.Quantity("A", 0.02)))
    def v(what: String) = Solve(bridge(what)).toOption.map(_.answer).flatMap(_.toDouble).get
    assertEqualsDouble(v("the total current drawn from the source"), 0.13636363636363635, 1e-9)   // the generator's answer
    val l3 = Circuit(List(Part("V", PartKind.Source, q("24 V"), Ends("A", "D")), Part("R1", PartKind.Resistor, q("50 ohm"), Ends("A", "B")),
      Part("R2", PartKind.Resistor, q("60 ohm"), Ends("A", "C")), Part("R3", PartKind.Resistor, q("100 ohm"), Ends("B", "D")),
      Part("R4", PartKind.Resistor, q("80 ohm"), Ends("C", "D")), Part("R5", PartKind.Resistor, q("30 ohm"), Ends("B", "C"))), "D",
      Ask("What power is dissipated in R5", AskKind.Quantity("W", 0.02)))
    assertEqualsDouble(Solve(l3).toOption.map(_.answer).flatMap(_.toDouble).get, 0.016447352766210618, 1e-9)
    assert(Solve(bridge("how pretty is it")).isLeft)
    // the parts carry different currents, and the question names none
    assert(Solve(bridge("What current flows?")).isLeft)
    // a part told by its value, when one part has it
    assertEqualsDouble(v("the current through the 40 ohm resistor"), v("the current through R3"), 1e-12)
    assert(Solve(bridge("the current through the 60 ohm resistor")).isLeft)
    val row = Circuit(List(Part("V", PartKind.Source, q("9 V"), Ends("b", "a")),
      Part("Resistor1", PartKind.Resistor, q("150 ohm"), Ends("a", "c")),
      Part("Resistor2", PartKind.Resistor, q("47 ohm"), Ends("c", "b"))), "b",
      Ask("What current flows through the circuit, in mA?", AskKind.Quantity("mA", 0.02)))
    assertEqualsDouble(Solve(row).toOption.flatMap(_.answer.toDouble).get, 45.68527918781726, 1e-6)

  test("the question picks what is answered: knaves counted, a reagent left over, a named key"):
    val st = Statements(List("A", "B"), List(Says("A", Statement.IsKnight("B", false)), Says("B", Statement.ExactlyKnights(1))),
      Ask("How many of them are knaves?", AskKind.Count))
    assertEquals(num(st), Right("1"))
    val r = Reaction(List(Species("X", q("12 g/mol"), 1, Side.Reactant), Species("Y", q("70 g/mol"), 2, Side.Reactant), Species("Z", q("150 g/mol"), 1, Side.Product)),
      List(Reagent("X", q("10 g")), Reagent("Y", q("20 g"))), None, Ask("How many grams of the other reagent are left over?", AskKind.Quantity("g", 0.02)))
    assertEqualsDouble(num(r).toOption.get.toDouble, 10 - 20.0 / 70 / 2 * 12, 1e-3)
    val h = Hashing(7, List(10, 17, 3), ProbeRule.Linear(1), 7, Ask("In which slot does key 17 land?", AskKind.Index(0)))
    assertEquals(num(h), Right("4"))

  test("the answer comes in the type the question asks for"):
    val l = Loan(q("1200"), List(RateSpan(1, 0.0)), q("100"), Nil, 6, Ask("the balance", AskKind.Typed(Ty.Frac)))
    assertEquals(Solve(l).map(_.answer.show), Right("600"))
    val c = Counting(3, 1, 3, List(Constraint.Increasing(true)), Ask("how many", AskKind.Typed(Ty.Pct)))
    assertEquals(Solve(c).map(_.answer), Right(Val.VPct(okay.calc.Rational(1))))   // 1 as a percent value is 100%
    assertEquals(Solve(c).map(_.answer.show), Right("100%"))
    val s = Subnet(Addr(Ip4.parse("192.168.4.77").get), 22, Ask("broadcast", AskKind.Typed(Ty.Ip)))
    assertEquals(Solve(s).map(_.answer.show), Right("192.168.7.255"))
    assert(Solve(Subnet(Addr(1L), 24, Ask("hosts", AskKind.Typed(Ty.Date)))).isLeft)

  /** a class's answer to a question, a number rounded; none when it is refused */
  private def of(p: Ask => Problem)(what: String): Option[String] =
    Solve(p(Ask(what, if what.startsWith("Which") then
      AskKind.Typed(Ty.Text) else AskKind.Quantity("", 0.01)))).toOption.map(_.answer.show)
      .map(s => s.toDoubleOption.fold(s)(d => BigDecimal(d).setScale(2, BigDecimal.RoundingMode.HALF_UP).toString))

  test("a growth: the increase, the yearly rate and the whole percent are three questions"):
    val g = of(Growth(100, 121, 2, _))
    assertEquals(g("the total absolute increase over the period"), Some("21.00"))
    assertEquals(g("the total increase, at a constant yearly rate"), Some("21.00"))
    assertEquals(g("the yearly percentage increase"), Some("10.00"))
    assertEquals(g("the yearly rate of increase"), Some("10.00"))
    assertEquals(g("the total growth in percent"), Some("21.00"))

  test("an order policy: of a quantity and its cost, the one named first is asked"):
    val e = of(Eoq(1000, 10, 2, _))
    assertEquals(e("the order quantity that minimizes the total cost"), Some("100.00"))
    assertEquals(e("How many units to order for minimum cost?"), Some("100.00"))
    assertEquals(e("the total cost at the economic order quantity"), Some("200.00"))
    assertEquals(e("How many orders a year?"), Some("10.00"))

  test("a price change: percent, money and units are not taken for each other"):
    val e = of(Elasticity(-2, 20, 18, 200, _))
    assertEquals(e("the percent change in revenue"), Some("8.00"))
    assertEquals(e("the new revenue"), Some("4320.00"))
    assertEquals(e("the new quantity"), Some("240.00"))
    assertEquals(e("the percent change in quantity demanded"), Some("20.00"))
    assertEquals(e("the new quantity after the price falls by 10 percent"), Some("240.00"))
    assertEquals(e("the new revenue after the price falls by 10 percent"), Some("4320.00"))
    assertEquals(e("the change in revenue"), None)

  test("a market: the price of buyers, of sellers, neither when both are named"):
    val m = of(Equilibrium(136, 2, 13, 1, 5, _))
    assertEquals(m("the equilibrium price paid by buyers"), Some("42.67"))
    assertEquals(m("the price sellers receive"), Some("37.67"))
    assertEquals(m("the gap of the buyers' price and the sellers' price"), None)

  test("a deposit: real value, real rate, nominal value; break-even in units or money"):
    val r = of(RealValue(5000, 0.09, 0.04, 4, _))
    assertEquals(r("worth after 4 years in purchasing power of today's money"), Some("6033.13"))
    assertEquals(r("the nominal worth after 4 years"), Some("7057.91"))
    assertEquals(r("what the real rate is worth"), Some("4.81"))
    val b = of(Breakeven(25, 10, 9000, 0, 0, _))
    assertEquals(b("How many units must be sold for the revenue to cover the costs?"), Some("600.00"))
    assertEquals((b("units to break even"), b("the break-even revenue")), (Some("600.00"), Some("15000.00")))

  test("a table: a slice by a value alone, averages, and what a slice cannot tell is refused"):
    val rows = List(("North", "C", 10), ("North", "B", 50), ("South", "C", 40), ("South", "C", 10), ("South", "A", 5))
    val t = of(Table(List(Column("region"), Column("product"), Column("amount", Ty.Int)),
      rows.map((r, p, n) => List(Val.VText(r), Val.VText(p), Val.int(n))), _))
    assertEquals(t("the total amount"), Some("115.00"))
    assertEquals(t("the total of C"), Some("60.00"))
    assertEquals(t("the total amount of product C"), Some("60.00"))
    assertEquals(t("Which region has the largest total amount?"), Some("North"))
    assertEquals(t("Which region has the highest average amount?"), Some("North"))
    assertEquals(t("Which region has the smallest average amount?"), Some("South"))
    assertEquals(t("the total amount in the region with the largest total"), Some("60.00"))
    assertEquals(t("What is the total amount of product B in the region that has the largest total?"), Some("50.00"))
    for what <- List("the total of amounts over 20", "the total of A and C", "the total without product C",
        "Which region has the most sales, by number of rows?") do assertEquals(t(what), None, what)

  test("an answer asked in percent is one, whichever way the unit is said; a sum of money is none"):
    def in(unit: String, what: String) = Solve(Elasticity(-0.5, 50, 45, 500, Ask(what, AskKind.Quantity(unit, 0.02))))
      .map(_.answer.show)
    assertEquals(in("%", "What is the percent change in revenue?"), Right("-5.5%"))
    assertEquals(in("percent", "the change in revenue"), Right("-5.5%"))
    assert(in("%", "the new quantity").isLeft)
    assertEquals(of(RealValue(1000, 0.05, 0.02, 3, _))("the real (purchasing-power) value of the deposit"),
      Some("1090.86"))

  test("a class with no solver says so"):
    assert(Solve(Table(Nil, Nil, ask)).isLeft)

class SolveTypedCountSuite extends munit.FunSuite:
  test("knights: a count asked as a typed Int is a number, not names (knights-L1-s11-1 of the hard set)"):
    val k = Statements(List("A", "B", "C", "D"), List(
      Says("A", Statement.ExactlyKnights(0)), Says("A", Statement.IsKnight("B", knight = false)),
      Says("B", Statement.ExactlyKnights(3)), Says("B", Statement.IsKnight("C", knight = true)),
      Says("C", Statement.IsKnight("A", knight = false)), Says("C", Statement.IsKnight("A", knight = false)),
      Says("D", Statement.IsKnight("B", knight = true)), Says("D", Statement.IsKnight("C", knight = true))),
      Ask("How many of them are knaves?", AskKind.Typed(Ty.Int)))
    assertEquals(Solve(k).map(_.answer.show), Right("1"))

class SolveGuardsSuite extends munit.FunSuite:
  private def q(s: String) = Q.parse(s).get
  private def loan(ask: String, unused: List[Unused] = Nil) =
    Loan(q("5000"), List(RateSpan(1, 0.09)), q("0"), Nil, 4, Ask(ask, AskKind.Quantity("currency", 0.01)), unused)

  test("a loan answers a balance, not a purchasing power or a net present value (held-out seed s12)"):
    assert(Solve(loan("Real purchasing power after 4 years in today's money")).isLeft)
    assert(Solve(loan("Net present value of the project")).isLeft)
    assert(Solve(loan("What is the balance right after the payment of month 4?")).isRight)

  test("a percent of the task dropped as unused is refused; one dropped for the answer's tolerance is fine"):
    val prose = "A deposit of 5000 earns 9% a year; inflation is 4% a year. 1% tolerance."
    val dropped = Validate.check(loan("balance", List(Unused("inflation is 4% a year", "handled outside the model"))), prose)
    assert(dropped.exists(_.message.contains("stated figure")), dropped.toString)
    val tol = Validate.check(loan("balance", List(Unused("1% tolerance", "the tolerance of the answer"))), prose)
    assert(!tol.exists(_.message.contains("stated figure")), tol.toString)
