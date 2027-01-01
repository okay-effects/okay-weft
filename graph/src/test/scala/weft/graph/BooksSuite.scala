package weft.graph

import okay.scala3.*

/** a book as a subsystem: what the gateway's door to books writes is read, and only what the book told is taken */
class BooksSuite extends munit.FunSuite:
  private val steps = "\n\nSteps:\n- kinetic_energy = 9 J by kinetic_energy" +
    "\n\nTaken to be so:\n- the laws below apply\n\nThe book:\n- “K = …”"
  private def number(reply: String) = BookSystem.read(reply).map((d, _) => Datum.number(d).get)

  test("the book's answer is its first sentence, a number in SI units; the unit and the reasons go with it") {
    assertEquals(BookSystem.read("**The kinetic energy is 9 J.**" + steps).map(_._1), Right(Datum.Int(9)))
    val told = BookSystem.read("**The kinetic energy is 9 J.**" + steps).toOption.get._2
    assert(told.startsWith("in J. ") && told.contains("Taken to be so"), told)
    assertEquals(number("**The energy of level is 6.02467*10^-20 J.**" + steps), Right(6.02467e-20))
    val against = "**The acceleration is -2.5 m/s^2, that is 2.5 m/s^2 against the direction counted as positive.**"
    assertEquals(number(against), Right(-2.5))
    assertEquals(number("**The probability of passing is 0.1917.**"), Right(0.1917))
    assertEquals(number("**The lorentz gamma factor is 5/4.**"), Right(1.25))
  }

  test("a model's own words, several values, or anything else are refused, with why") {
    val own = "> *Not from the book “physics” (time is not found from mass): the model's own words.*\n\n" +
      "**The time is 5 s.**"
    assertEquals(BookSystem.read(own),
      Left(Refusal.Unsupported("the book does not tell it: time is not found from mass")))
    assert(BookSystem.read("> *Not from the book “physics”: the model's own words.*\n\nThe").isLeft)
    assert(BookSystem.read("**The program gives more than one value for the power: 490 W, 19698 W.**" + steps).isLeft)
    assert(BookSystem.read("The kinetic energy is 9 J.").isLeft)
    assert(BookSystem.read("").isLeft)
  }

  /** a book that knows one thing; `asked`, the questions it got */
  private class Fake:
    var asked = Vector.empty[String]
    val system = BookSystem("physics", q => { asked :+= q
      if q.contains("kinetic energy") then "**The kinetic energy is 9 J.**" + steps
      else "> *Not from the book “physics”: the model's own words.*\n\n42" })

  test("a goal is a question in words, its $id among what the step rests on; the value stands in its place") {
    val f = Fake()
    assert(f.system.check("2 + 3", Set.empty).isLeft)
    assert(f.system.check("the kinetic energy of a body of $m kg", Set.empty).isLeft)
    val got = f.system.run(Request("book", "the kinetic energy of a body of $m kg at 3 m/s", Map("m" -> Datum.Int(2))))
    assertEquals(got.map(_.value), Right(Datum.Int(9)))
    assertEquals(f.asked, Vector("the kinetic energy of a body of 2 kg at 3 m/s"))
    val down = BookSystem("physics", _ => throw java.io.IOException("refused"))
      .run(Request("book", "how fast does it fall"))
    assert(down.left.exists(_.message.contains("could not be asked")), down.toString)
  }

  test("a shelf: who writes the question is told what each book is about; the gateway finds the book") {
    val reply = "{\"object\":\"list\",\"data\":[{\"id\":\"gases\",\"about\":\"pressure and heat\"}," +
      "{\"id\":\"motion\",\"about\":\"speed and force\"}]}"
    def use(setting: String) = BookSystem.of(setting, _ => reply).map(_.language.use)
    val all = use("http://g").get
    assert(all.contains("gases: pressure and heat; motion: speed and force"), all)
    assertEquals(BookSystem.of("http://g", _ => reply).map(_.book), Some("books"))
    assertEquals(use("http://g +books"), Some(all))
    val one = use("http://g org/m+motion").get
    assert(one.contains("motion: speed") && !one.contains("gases"), one)
    assertEquals(use("http://g org/m+gone"), None)
    assertEquals(use("http://g org/m"), None)
    assertEquals(BookSystem.of("http://g", _ => "{\"data\":[]}"), None)
    assertEquals(BookSystem.of("http://g", _ => throw java.io.IOException("down")), None)
    assertEquals(BookSystem.read("> *Not from the book “books” (no book of the shelf speaks of it): the model's own " +
      "words.*\n\n5"), Left(Refusal.Unsupported("the book does not tell it: no book of the shelf speaks of it")))
  }

  test("powers of ten and units of several parts are read, in one value and in several") {
    assertEquals(BookSystem.read("**The electric field is 500 m*kg*s^-3*A^-1.**").map(_._1), Right(Datum.Int(500)))
    val two = "4.81994*10^-19 J, 8.18676*10^-14 J"
    assertEquals(BookSystem.read(s"**The program gives more than one value for the energy: $two.**\n\nSteps"),
      Left(Refusal.Runtime(s"the book gives more than one value for the energy: $two; say more of what happens")))
  }

  test("a step of a plan is asked of the book, the next computes with what it told") {
    val f = Fake()
    val noExec: Exec.Host = js => fail(s"no model is asked: $js")
    def node(id: String, how: String, deps: List[String], goal: String) =
      Node(Id(id), Kind.Derive, goal, deps.map(Id(_)), Schema.Number(""), 0, How.Tool(how))
    val plan = Plan(Vector(node("m", "calc", Nil, "1 + 1"),
      node("e", "book", List("m"), "the kinetic energy of a body of $m kg at 3 m/s"),
      node("cost", "calc", List("e"), "$e * 100"),
      Node(Id("ans"), Kind.Answer, "", List(Id("cost")), Schema.Number(""), 0, How.Code("pick"))))
    val pick: Exec.Host = js => js.map(j => Result(j.node.id, Status.Proved, j.inputs.values.head.value, Nil, 0, ""))
    val out = Run.under(pick, new Store.Memory, registry = Exact.Registry(Vector(CalcSystem, f.system)))(
      Engine.run[Run.App](plan, Limits(minLevels = 1)))
    assertEquals(out.answer.map(r => Hybrid.text(r.value)), Some("900"))
    assertEquals(f.asked.size, 1)
  }

  test("the grammar of plans has the book only for a planner that says it has one") {
    val plan = """{"nodes":[{"id":"e","kind":"derive","how":"book","deps":[],"schema":"number",""" +
      """"goal":"the kinetic energy"}"""
    def open(want: String) = plan.foldLeft(Option(PlanGrammar.start(want)))((m, c) => m.flatMap(_.next(c))).isDefined
    assert(open("num+book"))
    assert(!open("num"))
    assert(!open(""))
  }

  /** a controller that says its lines one by one; what it was told is kept */
  private class Scripted(lines: String*) extends Chat("http://nowhere", "scripted"):
    var told = Vector.empty[(String, String)]
    override def ask(system: String, user: String, maxTokens: Int, kind: String, format: Option[String]) =
      told :+= (system -> user)
      (lines(math.min(told.size, lines.size) - 1), 1)

  test("a question that leaves out a number of the problem is sent back, once, before the book is asked") {
    val f = Fake()
    val nobody = Scripted("Why: none\nAnswer: 7")
    def ask(goal: String) = s"{\"do\":\"book\",\"goal\":\"$goal\"}"
    val whole = "the kinetic energy of a body of 2 kg at 3 m/s"
    val c = Scripted(ask("the kinetic energy of a body at 3 m/s"), ask(whole), "{\"do\":\"answer\",\"value\":\"9\"}")
    val r = Solver.solve(c, nobody, nobody, nobody, "A body of 2 kg moves at 3 m/s. Its energy?", book = Some(f.system))
    assertEquals((r.answer, r.steps.map(_.instrument), f.asked), ("9", Vector("book"), Vector(whole)))
    assert(c.told(1)._2.contains("with the number 2."), c.told(1)._2)
    // a price is of no quantity of the book: said the same again, it is asked
    val d = Scripted(ask(whole), ask(whole), "{\"do\":\"answer\",\"value\":\"9\"}")
    Solver.solve(d, nobody, nobody, nobody, "A body of 2 kg at 3 m/s, 5 euro a joule?", book = Some(f.system))
    assertEquals(f.asked.size, 2)
  }

  test("the controller asks the book, sees what it rests on, and may answer; not told, it goes another way") {
    val f = Fake()
    val nobody = Scripted("Why: none\nAnswer: 7")
    val c = Scripted("""{"do":"book","goal":"the kinetic energy of a body of 2 kg at 3 m/s"}""",
      """{"do":"answer","value":"9"}""")
    val r = Solver.solve(c, nobody, nobody, nobody, "What is the energy?", book = Some(f.system))
    assertEquals((r.answer, r.steps.map(_.instrument), r.ending), ("9", Vector("book"), "answered"))
    assert(c.told(0)._1.contains("""{"do":"book""""))
    assert(c.told(1)._2.contains("in J."), c.told(1)._2)
    val d = Scripted("""{"do":"book","goal":"the mood of a body of 2 kg"}""",
      """{"do":"think","goal":"q"}""", """{"do":"answer","value":"seven"}""")
    val s = Solver.solve(d, nobody, nobody, nobody, "What mood?", book = Some(f.system))
    assertEquals(s.steps.map(n => (n.instrument, n.value)).head, ("book", Value.Absent))
    assert(d.told(1)._2.contains("does not tell"), d.told(1)._2)
    // with no book there is no such instrument, and asking for it is told so
    val e = Scripted("""{"do":"book","goal":"the kinetic energy of it"}""", """{"do":"answer","value":"no"}""")
    Solver.solve(e, nobody, nobody, nobody, "What?", book = None)
    assert(!e.told(0)._1.contains("\"do\":\"book\""))
    assert(e.told(1)._2.contains("no book here"))
  }
