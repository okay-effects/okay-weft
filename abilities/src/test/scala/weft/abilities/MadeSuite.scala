package weft.abilities

import okay.effects.json.Json
import weft.graph.loop.Ty

import java.nio.file.Files

/** calculators a model makes: what code refuses, what is kept, who confirms */
class MadeSuite extends munit.FunSuite:
  private val distance = Made("travel-distance", "motion", "how far a body goes at a given steady speed in a given time",
    Vector(Place("v", "the speed", "m/s"), Place("t", "the time", "s")), Place("d", "the distance", "m"), "v * t")
  private val energy = Made("kinetic-energy", "mechanics", "kinetic energy of a body of given mass and speed",
    Vector(Place("m", "the mass", "kg"), Place("v", "the speed", "m/s")), Place("e", "the energy", "J"), "m * v^2 / 2")
  private val train = "A train goes 95 km/h. How many metres does it go in 12 s?"
  private def wrong(m: Made, q: String = train) = Made.wrong(m, q, Set("beam"))

  test("values come in the units a text has, the answer goes out in the unit asked"):
    assertEquals(distance.answer(Vector("v" -> "95 km/h", "t" -> "12 s")), Right("316.667 m"))
    assertEquals(distance.answer(Vector("v" -> "95 km/h", "t" -> "2 h"), "km"), Right("190 km"))
    assertEquals(distance.answer(Vector("v" -> "95 км/ч", "t" -> "2 ч"), "км"), Right("190 km"))
    assertEquals(distance.answer(Vector("v" -> "10 m/s", "t" -> "2 s"), "kg"), Right("20 m"))
    assert(distance.answer(Vector("v" -> "95 km", "t" -> "12 s")).isLeft)
    val price = Made("with-tax", "business", "a price with a given tax", Vector(Place("p", "the price", "money"),
      Place("r", "the tax rate", "")), Place("t", "the price with the tax", "money"), "p * (1 + r)")
    assertEquals(price.answer(Vector("p" -> "$1,200", "r" -> "20%")).map(_.toDouble), Right(1440.0))

  test("code refuses what it can: units, names, the question's own values, unknown signs"):
    assertEquals(wrong(distance), Vector.empty)
    assertEquals(wrong(energy), Vector.empty)
    List(distance.copy(formula = "v / t"), distance.copy(formula = "v + t"), distance.copy(formula = "v * 12[s]"),
      distance.copy(formula = "v * t * w"), distance.copy(formula = "v"), distance.copy(formula = "v % t"), distance.copy(formula = "v * 1000 / 3600 * t"),
      distance.copy(name = "beam"), distance.copy(name = "Travel Distance"), distance.copy(inputs = Vector.empty),
      distance.copy(output = Place("d", "the distance", "parsecs")), distance.copy(formula = ""))
      .foreach(m => assert(wrong(m).nonEmpty, m.toString))

  test("a lost factor fits the units: only a formula written apart shows it"):
    val lost = energy.copy(formula = "m * v^2")
    assertEquals(wrong(lost), Vector.empty)
    assert(!Made.same(energy, lost))
    assert(Made.same(energy, energy.copy(formula = "0.5 * m * v * v")))

  test("one calculator under other names and in another order is the same"):
    val other = Made("path-length", "motion", "length of the path from time and speed", Vector(Place("time", "", "h"),
      Place("speed", "", "km/h")), Place("path", "", "km"), "speed * time")
    assert(Made.equal(distance, other) && !Made.equal(distance, energy))

  test("kept as data; a changed definition is no longer confirmed; a wrong result suspends"):
    val c = Catalogue(Files.createTempDirectory("catalogue"))
    assertEquals(c.all, Vector.empty)
    val d = distance.copy(cases = Vector(Case(train, Vector("v" -> "95 km/h", "t" -> "12 s"), "")))
    c.put(d)
    assertEquals(c.all, Vector(d))
    assertEquals(Made.json(d)("cases").list.head("gives").string, "316.667 m")
    assertEquals(c.find(d.name).map(_.state), Some(Made.State.Provisional))
    assertEquals(c.confirm(d.name).map(m => (m.state, m.sure)), Some((Made.State.Confirmed, Sure.Read)))
    c.put(c.find(d.name).get.copy(formula = "2 * v * t"))
    assertEquals(c.find(d.name).map(_.state), Some(Made.State.Provisional))
    c.suspend(d.name, "twice too far")
    assertEquals(c.usable, Vector.empty)
    assertEquals(c.confirm("nothing"), None)

  // --- the model's part, with a model that writes what it is told to

  private def entry(m: Made) = Made.json(m).render
  private def making(c: Catalogue, entries: List[Made], apart: String, values: String = """{"v":"95 km/h","t":"12 s","unit_of_answer":"m"}""") =
    var left = entries
    Making(c, (_, ty) => ty match
      case Making.entry => { val m = left.head; if left.size > 1 then left = left.tail; entry(m) }
      case Making.formula => Json.obj("formula" -> Json.Str(apart)).render
      case _ => values, Set("beam"))
  private def empty() = Catalogue(Files.createTempDirectory("making"))

  test("a calculator is made when all agree, and answers other questions of its kind"):
    val c = empty()
    val made = making(c, List(distance), "t * v").make(train, None)
    assertEquals(made.map(_.cases.map(_.question)), Right(Vector(train)))
    c.put(made.toOption.get)
    making(c, Nil, "", """{"v":"3 m/s","t":"5 min","unit_of_answer":""}""")
      .solve(c.all.head, "Swims 3 m/s for 5 min, how far?") match
      case Reply.Answered(_, _, answer, sure) => assertEquals((answer, sure), ("900 m", Sure.Provisional))
      case other => fail(other.toString)

  test("told why and written again; not made when the second formula or the known answer says otherwise"):
    assert(making(empty(), List(distance.copy(formula = "v / t"), distance), "t * v").make(train, None).isRight)
    assert(making(empty(), List(distance), "2 * t * v").make(train, None).left.exists(_.contains("apart")))
    assert(making(empty(), List(distance), "t * v").make(train, Some("400 m")).left.exists(_.contains("400")))
    assert(making(empty(), List(distance), "t * v").make(train, Some("316.7 m")).isRight)

  test("a value's number is found behind a sign, not in its unit"):
    assertEquals(List("$187.40", "4 cm2", "9.81 m/s^2", "$1,200", "none", ":").map(Making.leading),
      List(Some("187.4"), Some("4"), Some("9.81"), Some("1200"), None, None))

  test("a number said in a word is stated"):
    val share = Made("bill-share", "everyday", "what each pays of a bill shared equally", Vector(Place("bill", "the bill",
      "money"), Place("people", "how many share it", "")), Place("each", "what each pays", "money"), "bill / people")
    making(empty(), Nil, "", """{"bill":"90","people":"4"}""").solve(share, "Four of us share a bill of $90.") match
      case Reply.Answered(_, _, answer, _) => assertEquals(answer, "22.5")
      case other => fail(other.toString)

  test("known already: the one there is told, not a second"):
    val c = empty(); c.put(distance)
    val again = distance.copy(name = "path-length", formula = "t * v")
    assertEquals(making(c, List(again), "t * v").make(train, None).map(_.name), Right("travel-distance"))

  test("a value not in the message, not stated, or left over is no answer"):
    val c = empty(); val m = making(c, Nil, "")
    assert(m.solve(distance, train).isInstanceOf[Reply.Answered])
    assert(m.solve(distance, train + " It stops for 4 s.").isInstanceOf[Reply.Cannot])
    assert(m.solve(distance, "A train goes 95 km/h. How far does it go?").isInstanceOf[Reply.Cannot])
    assert(making(c, Nil, "", """{"v":"95 km/h","t":"none"}""").solve(distance, train).isInstanceOf[Reply.Cannot])

  test("a person tries a calculator on values and takes it out of the catalogue: its file is kept aside"):
    val root = Files.createTempDirectory("taught")
    val taught = Taught(root)
    taught.catalogue.put(distance)
    assertEquals(taught.attempt("travel-distance", Vector("v" -> "10 m/s", "t" -> "3 s")), Right("30 m"))
    assert(taught.attempt("travel-distance", Vector("v" -> "10 kg", "t" -> "3 s")).isLeft)
    assert(taught.catalogue.remove("travel-distance") && !taught.catalogue.remove("travel-distance"))
    assertEquals(taught.catalogue.all, Vector.empty)
    assert(Files.exists(root.resolve("calculators/removed/travel-distance.json")))
