package weft.graph.loop

class ValidateSuite extends munit.FunSuite:
  private def q(s: String) = Q.parse(s).get
  private val ask = Ask("slot", AskKind.Index(0))

  test("12,000 is one number, the years of the flows are counted, no tolerance is asked for"):
    def money(t: String) = Q.parse(t).get
    val loan = Loan(money("12000"), List(RateSpan(1, 0.06)), money("500"), Nil, 12,
      Ask("balance", AskKind.Quantity("USD", 0)))
    assertEquals(Validate.check(loan,
      "I borrow $12,000 at 6% a year and pay 500 a month. What is left after 12 months?"), Nil)
    val npv = Npv(1000, List(400, 500, 600), 0.08, Ask("npv", AskKind.Quantity("USD", 0.01)))
    assertEquals(Validate.check(npv,
      "Pay 1000 now, get 400, 500 and 600 at the ends of years 1, 2 and 3. The rate is 8%."), Nil)

  test("a power of a unit is no figure, years are months times twelve, the ask is in English"):
    def money(t: String) = Q.parse(t).get
    val loan = Loan(money("12000 rub"), List(RateSpan(1, 0.06)), money("500"), Nil, 24,
      Ask("balance", AskKind.Quantity("USD", 0)))
    val prose = "Взял 12 000 под 6% годовых, плачу по 500 в месяц. Сколько останется через два года?"
    assertEquals(Validate.check(loan, Plain.figures(prose)), Nil)
    assert(Validate.check(loan.copy(ask = loan.ask.copy(what = "остаток долга")), Plain.figures(prose))
      .exists(_.toString.contains("ask.what")))
    assert(Validate.check(loan.copy(months = 48), Plain.figures(prose)).nonEmpty)

  test("one gene named twice, or none of the offspring where the task says all, is refused"):
    val prose = "Both parents are Aa. What are the chances that all three of their kids show the recessive trait?"
    val good = Genetics("Aa", "Aa", List(Trait("A", false)), 3, 3, false, Ask("chance", AskKind.Quantity("", 0)))
    assertEquals(Validate.check(good, prose), Nil)
    assert(Validate.check(good.copy(phenotype = List(Trait("A", true), Trait("a", false))), prose).nonEmpty)
    assert(Validate.check(good.copy(count = 0), prose).nonEmpty)
    assertEquals(Validate.check(good.copy(count = 0), prose.replace("all", "none of the")), Nil)

  test("a date in words is the date held, another one is refused"):
    def d(s: String) = Dates(java.time.LocalDate.parse(s), None, 45, Span.Days, false, DateWanted.TheDate,
      Ask("the last day", AskKind.Typed(Ty.Date)))
    val prose = Plain.figures("Пробный период 45 дней начался 20 ноября 2026 года. Когда он закончится?")
    assertEquals(Validate.check(d("2026-11-20"), prose), Nil)
    assert(Validate.check(d("2026-11-21"), prose).nonEmpty)

  test("a count is not of the largest, and leaves out no figure the task states"):
    val guests = "Of 36 guests, 22 speak Polish, 12 speak Czech and 26 speak Greek. Everyone speaks at least one of " +
      "the three, and at least 5 speak all three. What is the largest number of guests who can speak exactly two?"
    val unused = List("22", "12", "26", "5").map(Unused(_, "the model has no field for it"))
    val wrong = Counting(3, 1, 36, List(Constraint.SumIs(36)), Ask("the number of ways", AskKind.Count), unused)
    val said = Validate.check(wrong, guests).map(_.toString)
    assert(said.exists(_.contains("largest")) && said.exists(_.contains("'22'")), said)
    val dice = "How many ways can 3 dice show a sum of 10? Dice show 1 to 6."
    val good = Counting(3, 1, 6, List(Constraint.SumIs(10)), Ask("the number of ways", AskKind.Count))
    assertEquals(Validate.check(good, dice), Nil)
    assertEquals(Validate.check(good, dice + " At least one way is known."), Nil)
    assert(Validate.check(good.copy(unused = List(Unused("the first shows 4", "not held"))), dice).nonEmpty)
    assert(Validate.check(good, dice + " Какая наибольшая сумма?").nonEmpty)

  test("a key held as the modulus is refused"):
    val prose = "A table has 7 slots. Insert keys 10, 17, 3 with h(k) = k mod 7 and linear probing step 1."
    val good = Hashing(7, List(10, 17, 3), ProbeRule.Linear(1), 7, ask)
    assertEquals(Validate.check(good, prose), Nil)
    assert(Validate.check(good.copy(modulus = 3), prose).exists(_.path == "modulus"))
    assertEquals(Validate.check(good, prose.replace("k mod 7", "k mod m, m = 7")), Nil)

  test("the last digit is the rest by ten"):
    val m = ModPow(7, 2026, 10, Ask("last digit", AskKind.Typed(Ty.Int)))
    assertEquals(Validate.check(m, "What's the last digit of 7^2026?"), Nil)
    assert(Validate.check(m, "What is 7^2026?").nonEmpty)
    assert(Validate.check(m.copy(modulus = 12), "What's the last digit of 7^2026?").nonEmpty)

  test("an equation the task does not write is held when its atoms balance"):
    def of(k: Int) = Reaction(List(Species("H2", q("2.016 g/mol"), k, Side.Reactant), Species("O2", q("32 g/mol"), 1,
      Side.Reactant), Species("H2O", q("18.015 g/mol"), 2, Side.Product)), List(Reagent("H2", q("8 g"), 1)), None,
      Ask("mass of H2O", AskKind.Quantity("g", 0.01)))
    val prose = "How many grams of water from burning 8 g of hydrogen in plenty of oxygen? H2 is 2.016 g/mol, H2O 18.015."
    assertEquals(Validate.check(of(2), prose), Nil)
    assert(Validate.check(of(3), prose).nonEmpty)
    assertEquals(Formula.atoms("Ca(OH)2"), Some(Map("Ca" -> 1, "O" -> 2, "H" -> 2)))
    assertEquals(List("water", "Xy2", "(OH", "").map(Formula.atoms), List(None, None, None, None))

  test("people counted from their list, and 'both', are no invented numbers"):
    val prose = "One of A and B lies always, the other never. A says: B lies. B says: we are both honest. Who lies?"
    val m = Statements(List("A", "B"), List(Says("A", Statement.IsKnight("B", false)),
      Says("B", Statement.ExactlyKnights(2))), Ask("Who lies?", AskKind.Choice(List("A", "B"))))
    assertEquals(Validate.check(m, prose), Nil)
    assert(Validate.check(m, prose.replace("both ", "")).nonEmpty)

  test("the two of 'no two neighbours are equal' is in the constraint"):
    val m = Counting(7, 1, 6, List(Constraint.SumIs(17), Constraint.NoEqualNeighbours), Ask("how many", AskKind.Count))
    def issues(rule: String) =
      Validate.check(m, s"Count the sequences of 7 integers, each from 1 to 6, whose sum is 17 and in which $rule equal.")
    assertEquals(issues("no two neighbouring numbers are"), Nil)
    assertEquals(issues("neighbours are never"), Nil)

  test("the main memory written as a cache that never hits is refuted: it would be paid twice"):
    val q = (t: String) => Q.parse(t).get
    val m = MemoryHierarchy(List(Level("L1", 0.9, q("1 ns")), Level("Main", 0, q("80 ns"))), q("80 ns"),
      Ask("average access time", AskKind.Quantity("ns", 0.01)))
    val prose = "L1 hit rate 0.9, access time 1 ns. Main memory takes 80 ns. Average access time?"
    assert(Validate.check(m, prose).exists(_.toString.contains("never hits")))
    assertEquals(Validate.check(m.copy(levels = m.levels.take(1)), prose), Nil)

  test("a good hashing model passes"):
    val prose = "A table has 7 slots. Insert keys 10, 17, 3 with h(k) = k mod 7 and linear probing step 1."
    val m = Hashing(7, List(10, 17, 3), ProbeRule.Linear(1), 7, ask)
    assertEquals(Validate.check(m, prose), Nil)

  test("a number the prose states and the model drops is incomplete; a dropped one listed as unused is fine"):
    val prose = "A table has 7 slots. Insert keys 10, 17 and 3; the room is 21 degrees."
    val m = Hashing(7, List(10, 17, 3), ProbeRule.Linear(1), 7, ask)
    assert(Validate.check(m, prose).exists(i => i.kind == IssueKind.Incomplete && i.message.contains("21")))
    assertEquals(Validate.check(m.copy(unused = List(Unused("21 degrees", "temperature does not matter"))), prose).count(_.message.contains("21")), 0)

  test("a number the model invented is refuted"):
    val prose = "A table has 7 slots. Insert keys 10 and 17 with linear probing step 1."
    val m = Hashing(7, List(10, 17, 99), ProbeRule.Linear(1), 7, ask)
    assert(Validate.check(m, prose).exists(_.message.contains("99")))

  test("a reaction: a molar mass in the wrong dimension and a reagent that is no species"):
    val m = Reaction(List(Species("H2", q("2.016 g"), 2, Side.Reactant), Species("H2O", q("18 g/mol"), 2, Side.Product)),
      List(Reagent("O2", q("4 g"))), None, ask)
    val issues = Validate.typed(m) ++ Validate.consistent(m)
    assert(issues.exists(i => i.kind == IssueKind.Typed && i.path == "species[0].molarMass"))
    assert(issues.exists(i => i.kind == IssueKind.Inconsistent && i.path == "reagents[0].species"))

  test("scheduling: a cycle and a loose job name"):
    val m = Scheduling(List(Job("a", q("1 h")), Job("b", q("1 h"))), List(Prec("a", "b"), Prec("b", "a"), Prec("a", "c")), 2, ask)
    val issues = Validate.consistent(m)
    assert(issues.exists(_.message.contains("cycle")))
    assert(issues.exists(_.path == "precedes[2]"))

  test("a circuit with a loose end and no ground node"):
    val m = Circuit(List(Part("R1", PartKind.Resistor, q("10 ohm"), Ends("a", "b"))), "g", ask)
    val issues = Validate.consistent(m)
    assert(issues.exists(_.message.contains("loose end")))
    assert(issues.exists(_.path == "ground"))
    assert(issues.exists(_.message.contains("source")))

  test("a grid cell outside the grid; a table row of the wrong width"):
    assert(Validate.consistent(GridPaths(3, 3, Cell(0, 0), Cell(3, 3), Nil, PathRule.Free, ask)).exists(_.path == "goal"))
    val t = Table(List(Column("n", Ty.Int)), List(List(Val.int(1), Val.int(2))), ask)
    assert(Validate.consistent(t).exists(_.path == "rows[0]"))

  test("a percent held as a fraction, a month after the one said, and money words are not errors"):
    val prose = "A loan of 20000 dollars at 6% a year; after month 6 the rate is 8%. Pay 500 a month for 30 months. What is the balance?"
    val m = Loan(q("20000"), List(RateSpan(1, 0.06), RateSpan(7, 0.08)), q("500"), Nil, 30, Ask("balance", AskKind.Quantity("dollars", 0.01)))
    assertEquals(Validate.check(m, prose).map(_.toString), Nil)

  test("digits inside names, and a stated 0 or 1, are not values the model must hold"):
    val prose = "One at a time. Resistor R5 is 30 ohm between B and C, node D is 0 V."
    assertEquals(Validate.numbers(prose).map(_.toInt), Set(1, 30, 0))
    val m = Circuit(List(Part("V", PartKind.Source, q("0 V"), Ends("B", "D")), Part("R5", PartKind.Resistor, q("30 ohm"), Ends("B", "C"))), "D", Ask("v", AskKind.Count))
    assert(!Validate.complete(m, prose).exists(_.message.startsWith("the prose states")))

  test("addresses, fractions and dates are read as their types, not as stray numbers"):
    val sc = Validate.scan("Host 10.253.49.106/22 sees 9/16 of the load on 2026-12-18, and 18.12.2026 is the same day.")
    assertEquals(sc.opaque, Set("ip:10.253.49.106", "date:2026-12-18"))
    assert(sc.nums.contains(BigDecimal("0.5625")) && sc.nums.contains(BigDecimal(22)))
    assert(!sc.nums.contains(BigDecimal(253)) && !sc.nums.contains(BigDecimal(2026)))
    val prose = "A host has the address 10.253.49.106 with prefix 22. What is its broadcast address?"
    val ok = Subnet(Addr(Ip4.parse("10.253.49.106").get), 22, Ask("broadcast", AskKind.Typed(Ty.Ip)))
    assertEquals(Validate.check(ok, prose), Nil)
    val wrong = ok.copy(address = Addr(Ip4.parse("10.253.49.107").get))
    assert(Validate.check(wrong, prose).exists(_.message.contains("10.253.49.106")) && Validate.check(wrong, prose).exists(_.message.contains("107")))

  test("a name the writer gives a fact or an item is not asked of the prose; its value is, and a species' formula is"):
    val prose = "A 12 V battery drives a lamp. What is the voltage?"
    val other = Other(List(Fact("source voltage", Some(Val.VQty(q("12 V"))), "12 V battery"),
      Fact("lamp", None, "a lamp")), List(Link("source voltage", "lamp", "drives")), Ask("the voltage", AskKind.Index(0)))
    assertEquals(Validate.complete(other, prose).filter(_.message.contains("name")), Nil)
    // a value the prose never states is still refuted
    val invented = other.copy(facts = Fact("source voltage", Some(Val.VQty(q("13 V"))), "13 V") :: other.facts.tail)
    assert(Validate.complete(invented, prose).exists(_.message.contains("13")))
    val r = Reaction(List(Species("N2", q("28 g/mol"), 1, Side.Reactant)), Nil, None, ask)
    assert(Validate.complete(r, "Burn 4 g of H2.").exists(_.message.contains("'N2'")))

  test("units a task writes as words are known: years, cm2, today's money; an unknown one is still refused"):
    def unitIssue(u: String) = Validate.typed(Hashing(7, List(1), ProbeRule.Linear(1), 7, Ask("x", AskKind.Quantity(u, 0.01))))
      .exists(_.path == "ask.kind.unit")
    for u <- List("years", "cm2", "today's money", "real dollars", "N/cm2", "days") do assert(!unitIssue(u), u)
    assert(unitIssue("furlongs"))

  test("a percent held as a whole number is refused, in every class that has a rate"):
    val ask = Ask("worth in today's money", AskKind.Quantity("", 0.01))
    def wrong(p: Problem, prose: String) = Validate.percents(p, prose).map(_.path)
    val deposit = "A deposit of 5000 earns 9% a year; inflation is 4% a year. Worth after 4 years? (1% tolerance)"
    assertEquals(wrong(RealValue(5000, 9, 4, 4, ask), deposit), List("nominalRate", "inflation"))
    assertEquals(wrong(RealValue(5000, 0.09, 0.04, 4, ask), deposit), Nil)
    assertEquals(wrong(RealValue(5000, 0.09, 1, 4, ask), deposit), List("inflation"))
    assertEquals(wrong(RealValue(5000, 1.2, 1, 4, ask), "earns 120 percent, inflation 100%"), Nil)
    assertEquals(wrong(Npv(1000, List(500), 5, ask), "pay 1000, get 500, rate 5 percent"), List("rate"))
    assertEquals(wrong(Npv(1000, List(500), 0.05, ask), "pay 1000, get 500, rate 0.05"), Nil)
    def loan(r: Double) = Loan(q("1200"), List(RateSpan(1, r)), q("100"), Nil, 6, ask)
    assertEquals(wrong(loan(0.5), "a loan of 1200 at 0.5% a year"), List("rates[0].annualRate"))
    assertEquals(wrong(loan(0.005), "a loan of 1200 at 0.5% a year"), Nil)

  test("the answer's tolerance the prose states is held by the ask"):
    val prose = "A simply supported beam of length 3 m carries a point load of 1000 N at mid-span. Rectangular section " +
      "20 mm wide, 40 mm high, E = 70 GPa. Maximum deflection in mm? Answer with the number (2% tolerance)."
    val b = Beam(q("3 m"), q("1000 N"), q("20 mm"), q("40 mm"), q("70 GPa"), Ask("deflection", AskKind.Quantity("mm", 0.02)))
    assertEquals(Validate.complete(b, prose), Nil)
