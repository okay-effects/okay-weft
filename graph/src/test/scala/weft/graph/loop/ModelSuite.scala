package weft.graph.loop

class ModelSuite extends munit.FunSuite:
  private def q(t: String) = Q.parse(t).getOrElse(fail(s"no quantity: $t"))

  test("a quantity keeps its text and its dimension; an unknown unit is no quantity") {
    assertEquals(q("9 g").text, "9 g")
    assert(q("2.016 g/mol").dim != q("9 g").dim)
    assertEquals(q("12 V").dim, q("12 V").dim)
    assert(Q.parse("5 furlongs").isEmpty)
    assert(Q.count(3).isCount)
  }

  test("a reaction lists every number and name the prose gave, so completeness can be checked") {
    val m = Reaction(
      List(Species("H2", q("2.016 g/mol"), 2, Side.Reactant), Species("O2", q("31.998 g/mol"), 1, Side.Reactant), Species("H2O", q("18.015 g/mol"), 2, Side.Product)),
      List(Reagent("H2", q("9 g")), Reagent("O2", q("19 g"))), None, Ask("mass of H2O", AskKind.Quantity("g", 0.02)))
    assertEquals(m.classId, "reaction")
    val texts = m.mentions.map(_.text)
    for t <- List("9 g", "19 g", "2.016 g/mol", "31.998 g/mol", "18.015 g/mol", "H2O") do assert(texts.contains(t), t)
    assert(m.graph.isEmpty)
  }

  test("a circuit is a graph: its parts are edges with named ends") {
    val m = Circuit(List(
      Part("V", PartKind.Source, q("12 V"), Ends("A", "D")), Part("R1", PartKind.Resistor, q("60 ohm"), Ends("A", "B")), Part("R3", PartKind.Resistor, q("40 ohm"), Ends("B", "D"))),
      "D", Ask("current", AskKind.Quantity("A", 0.02)))
    val g = m.graph.get
    assertEquals(g.nodes, Set("A", "B", "D"))
    assertEquals(g.edges.size, 3)
    assert(m.mentions.exists(_.text == "60 ohm"))
  }

  test("a schedule is a graph of jobs by precedence; statements are a graph of who speaks about whom") {
    val s = Scheduling(List(Job("A", q("2 h")), Job("B", q("3 h"))), List(Prec("A", "B")), 2, Ask("hours", AskKind.Count))
    assertEquals(s.graph.get.edges, List(("A", "B", "before")))
    val k = Statements(List("A", "B"), List(Says("A", Statement.IsKnight("B", knight = false)), Says("B", Statement.ExactlyKnights(1))), Ask("knaves", AskKind.Count))
    assertEquals(k.graph.get.edges, List(("A", "B", "says-about")))
    assert(k.mentions.exists(m => m.path.endsWith("count")))
  }

  test("every class is named once and has a classId; the escape exists") {
    val ms: List[Problem] = List(
      Reaction(Nil, Nil, None, Ask("x", AskKind.Count)), Circuit(Nil, "D", Ask("x", AskKind.Count)), Scheduling(Nil, Nil, 2, Ask("x", AskKind.Count)),
      GridPaths(3, 3, Cell(0, 0), Cell(2, 2), Nil, PathRule.Free, Ask("x", AskKind.Count)), Statements(Nil, Nil, Ask("x", AskKind.Count)),
      Loan(q("1000 1"), Nil, q("10 1"), Nil, 12, Ask("x", AskKind.Count)), Hashing(11, List(3), ProbeRule.Linear(1), 11, Ask("x", AskKind.Index(0))),
      Counting(8, 1, 7, List(Constraint.SumIs(21), Constraint.NoEqualNeighbours), Ask("x", AskKind.Count)),
      Assignment(Nil, Nil, Nil, Ask("x", AskKind.Count)), Subnet(Addr(Ip4.parse("10.0.0.1").get), 24, Ask("x", AskKind.Count)),
      ModPow(2, 10, 7, Ask("x", AskKind.Count)),
      Beam(q("1 m"), q("1 N"), q("1 mm"), q("1 mm"), q("1 GPa"), Ask("x", AskKind.Count)),
      Projectile(q("1 m/s"), 30, q("0 m"), q("9.81 m/s^2"), Ask("x", AskKind.Count)),
      MemoryHierarchy(Nil, q("80 ns"), Ask("x", AskKind.Count)),
      Genetics("Aa", "Aa", Nil, 1, 1, false, Ask("x", AskKind.Count)), Table(Nil, Nil, Ask("x", AskKind.Count)),
      Program(List("answer = 1"), Ask("x", AskKind.Count)),
      Npv(1000, List(500), 0.1, Ask("x", AskKind.Count)), RealValue(1000, 0.07, 0.02, 5, Ask("x", AskKind.Count)),
      Dates(java.time.LocalDate.of(2026, 1, 1), None, 1, Span.Days, false, DateWanted.TheDate, Ask("x", AskKind.Count)),
      Growth(1, 2, 3, Ask("x", AskKind.Count)), Eoq(1, 1, 1, Ask("x", AskKind.Count)),
      Breakeven(2, 1, 1, 0, 0, Ask("x", AskKind.Count)), Elasticity(-1, 1, 2, 1, Ask("x", AskKind.Count)),
      Stats(List(1.0), Ask("x", AskKind.Count)), Equilibrium(1, 1, 1, 1, 0, Ask("x", AskKind.Count)),
      Other(Nil, Nil, Ask("x", AskKind.Count)))
    assertEquals(ms.map(_.classId).sorted, Problem.classes.sorted)
    // every class has a consistency check and a solver entry: none may throw (a MatchError ended a whole run, fin24)
    ms.foreach { m => Validate.consistent(m); Solve(m) }
  }
