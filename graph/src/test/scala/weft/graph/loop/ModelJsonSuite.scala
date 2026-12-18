package weft.graph.loop


class ModelJsonSuite extends munit.FunSuite:
  private def q(s: String) = Q.parse(s).get
  private val ask = Ask("how many", AskKind.Count)

  private val samples: List[Problem] = List(
    Reaction(List(Species("H2", q("2.016 g/mol"), 2, Side.Reactant), Species("H2O", q("18.015 g/mol"), 2, Side.Product)),
      List(Reagent("H2", q("4 g"), 0.9)), Some(0.8), Ask("mass of H2O", AskKind.Quantity("g", 0.01)),
      List(Unused("temperature 25 C", "irrelevant"))),
    Circuit(List(Part("R1", PartKind.Resistor, q("10 ohm"), Ends("a", "b")), Part("V", PartKind.Source, q("12 V"), Ends("a", "g"))), "g", ask),
    Scheduling(List(Job("x", q("3 h")), Job("y", q("2 h"))), List(Prec("x", "y")), 2, ask),
    GridPaths(3, 3, Cell(0, 0), Cell(2, 2), List(Cell(1, 1)), PathRule.MaxTurns(2), ask),
    Statements(List("A", "B"), List(Says("A", Statement.IsKnight("B", false)), Says("B", Statement.ExactlyKnights(1))),
      Ask("who", AskKind.Choice(List("A", "B")))),
    Loan(q("1000"), List(RateSpan(1, 0.05)), q("100"), List(OneOff(3, q("50"), true)), 12, ask),
    Hashing(7, List(10, 17, 3), ProbeRule.Linear(1), 7, Ask("slot", AskKind.Index(0))),
    Counting(4, 1, 3, List(Constraint.SumIs(6), Constraint.NoEqualNeighbours, Constraint.Each(1, 3), Constraint.Increasing(true)), ask),
    Table(List(Column("n", Ty.Int)), List(List(Val.int(1)), List(Val.int(2))), ask),
    Other(List(Fact("a", Some(Val.VQty(q("3 m"))), "three metres"), Fact("b", None, "a thing")), List(Link("a", "b", "on")), ask))

  test("every class round-trips through JSON"):
    samples.foreach { p =>
      val text = ModelJson.encode(p).render
      assertEquals(ModelJson.decode(text).map(_.toString), Right(p.toString), text)
      // a value of its type, whole, and its text under its grammar
      assertEquals(Typing.check(Problem.typed.ty, Problem.typed.toVal(p)), Nil, text)
      val end = text.foldLeft(G.of(Problem.typed.ty))((g, c) => if g == G.Fail then G.Fail else g.d(c))
      assert(end != G.Fail && end.nullable, s"the grammar refuses $text")
    }

  test("the encoding of every class is a text of the grammar"):
    samples.foreach { p =>
      val text = ModelJson.encode(p).render
      val end = text.foldLeft(Option[weft.graph.GrammarMode](ModelJson.start))((m, c) => m.flatMap(_.next(c)))
      assert(end.exists(_.done), s"${p.classId}: $text")
    }

  test("the grammar refuses a wrong field and a broken text"):
    val text = ModelJson.encode(samples.head).render
    def walks(t: String) = t.foldLeft(Option[weft.graph.GrammarMode](ModelJson.start))((m, c) => m.flatMap(_.next(c)))
    assert(walks(text.replace("\"species\"", "\"specie\"")).isEmpty)
    assert(walks("{\"class\":\"nope\"").isEmpty)
    assert(!walks(text.dropRight(1)).exists(_.done))

  test("a unit okay-calc does not know is an error in words"):
    val text = ModelJson.encode(samples(5)).render.replace("1000", "1000 zorks")
    assert(ModelJson.decode(text).left.exists(_.contains("principal")))

  test("typed values: a fact's value of its type, a typed column, an address, round-trip and grammar"):
    import okay.calc.Rational
    val p = Other(List(Fact("share", Some(Val.VFrac(Rational(9, 16))), "9/16 of them"), Fact("tax", Some(Val.VPct(Rational(1, 50))), "2%"),
      Fact("host", Some(Val.VIp(Ip4.parse("10.253.49.106").get)), "the host"), Fact("day", Some(Val.VDate(java.time.LocalDate.of(2026, 12, 18))), "today")),
      Nil, Ask("the share", AskKind.Typed(Ty.Frac)))
    val text = ModelJson.encode(p).render
    assertEquals(ModelJson.decode(text).map(_.toString), Right(p.toString), text)
    assert(text.contains("\"9/16\"") && text.contains("\"2%\"") && text.contains("\"10.253.49.106\"") && text.contains("2026-12-18"))
    val end = text.foldLeft(Option[weft.graph.GrammarMode](ModelJson.start))((m, c) => m.flatMap(_.next(c)))
    assert(end.exists(_.done), text)
    val s = Subnet(Addr(Ip4.parse("192.168.4.77").get), 22, Ask("broadcast", AskKind.Typed(Ty.Ip)))
    assertEquals(ModelJson.decode(ModelJson.encode(s).render).map(_.toString), Right(s.toString))
    val t = Table(List(Column("n", Ty.Int), Column("ratio", Ty.Frac)), List(List(Val.int(1), Val.VFrac(Rational(1, 3)))), ask)
    assertEquals(ModelJson.decode(ModelJson.encode(t).render).map(_.toString), Right(t.toString))

  test("a value that is not of its stated type is refused with its place and reason"):
    val p = Other(List(Fact("host", Some(Val.VIp(1L)), "the host")), Nil, ask)
    val bad = ModelJson.encode(p).render.replace("0.0.0.1", "10.256.1.1")
    assert(ModelJson.decode(bad).left.exists(m => m.contains("facts[0].value") && m.contains("IPv4")), ModelJson.decode(bad).toString + " / " + ModelJson.encode(p).render)
    val worse = ModelJson.encode(p).render.replace("\"t\":\"Ip\"", "\"t\":\"Frac\"")
    assert(ModelJson.decode(worse).isLeft)
    // the grammar will not write an address with letters in it
    val walks = ModelJson.encode(p).render.replace("0.0.0.1", "10.x.1.1").foldLeft(Option[weft.graph.GrammarMode](ModelJson.start))((m, c) => m.flatMap(_.next(c)))
    assert(walks.isEmpty || !walks.exists(_.done))
