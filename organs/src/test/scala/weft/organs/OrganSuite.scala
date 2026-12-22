package weft.organs

import okay.frames.{Choice, Hole, Space}
import okay.scala3.*

/** a till: what is ordered and how many; the price is computed exactly */
object Till extends Space[Map[String, Int], (String, Int)]:
  def name = "till"
  private def numbers(text: String) = "\\d+".r.findAllIn(text).toVector.distinct

  def next(menu: Map[String, Int], text: String, chosen: Vector[Choice]) = chosen.size match
    case 0 => Some(Hole("item", menu.keys.toVector.sorted))
    case 1 => Some(Hole("count", numbers(text)))
    case _ => None
  def assemble(menu: Map[String, Int], chosen: Vector[Choice]) =
    chosen.map(_.option) match
      case Vector(item, n) => n.toIntOption.map(item -> _)
      case _ => None
  def path(menu: Map[String, Int], t: (String, Int)) = Vector(Choice("item", t._1), Choice("count", t._2.toString))
  def say(menu: Map[String, Int], t: (String, Int), language: String) = s"order ${t._2} of ${t._1}"
  def parse(menu: Map[String, Int], words: String, language: String) = words match
    case s"order $n of $item" => n.toIntOption.map(item -> _)
    case _ => None

class OrganSuite extends munit.FunSuite:
  private val menu = Map("tea" -> 3, "coffee" -> 5)
  private def price(m: Map[String, Int], t: (String, Int)): Either[String, Int] =
    m.get(t._1).map(_ * t._2).toRight(s"no `${t._1}`")
  private val organ = Organ("till", "1", Till, price)
  private val cases = Vector(
    Case(menu, "2 teas please", "tea" -> 2, 6),
    Case(menu, "3 coffee, table 7", "coffee" -> 3, 15))

  private def installed = Installed.install(organ, cases, Seq("en")).fold(b => fail(b.mkString("; ")), identity)

  /** a weigher that knows the words: the item named gets 4, the count written first gets 2, the rest 0 */
  private def weigher(text: String, chosen: Vector[Choice], hole: Hole): Vector[Double] = hole.name match
    case "organ" => hole.options.map(o => if o == "till" && text.contains("coffee") then 3.0 else
        if o == Route.none then 1.0 else 0.0)
    case "item" => hole.options.map(o => if text.contains(o) then 4.0 else 0.0)
    case _ => hole.options.map(o => if text.indexOf(o) == text.indexWhere(_.isDigit) then 2.0 else 0.0)

  private def answer[A](p: A ! Weigh): A = run(Weigh.handler(weigher)(p))

  test("install: the laws hold") {
    assert(Installed.install(organ, cases, Seq("en")).isRight)
  }

  test("install: a wrong reference, a fast handler that differs, and no case are refused") {
    val wrong = Installed.install(organ.copy(reference = (_, _) => Right(0)), cases, Seq("en"))
    assertEquals(wrong.left.map(_.map(_.law).distinct), Left(Vector("reference")))
    val fast = Installed.install(organ.copy(fast = Some((m, t) => price(m, t).map(_ + 1))), cases, Seq("en"))
    assertEquals(fast.left.map(_.map(_.law).distinct), Left(Vector("fast")))
    assert(Installed.install(organ, Vector.empty, Seq("en")).isLeft)
  }

  test("a clear question is answered exactly and said back") {
    answer(Read[Map[String, Int], (String, Int), Int, Weigh](installed, menu, "3 coffee please", Bar(1.0), "en")) match
      case Reply.Answered(term, said, value, trace) =>
        assertEquals((term, said, value), ("coffee" -> 3, "order 3 of coffee", 15))
        assertEquals(trace.least, 4.0) // the one number is forced, not weighed
      case other => fail(other.toString)
  }

  test("below the bar the reading stops at the hole, and a person's word resumes it") {
    val o = installed
    answer(Read[Map[String, Int], (String, Int), Int, Weigh](o, menu, "3 of the usual", Bar(1.0), "en")) match
      case Reply.Asked(reading, hole, _) =>
        assertEquals(hole.name, "item")
        answer(Read.from[Map[String, Int], (String, Int), Int, Weigh](o, reading.chose("tea"), Bar(1.0), "en")) match
          case Reply.Answered(_, _, value, _) => assertEquals(value, 9)
          case other => fail(other.toString)
      case other => fail(other.toString)
  }

  test("a text with no number has no meaning here") {
    answer(Read[Map[String, Int], (String, Int), Int, Weigh](installed, menu, "coffee", Bar.none, "en")) match
      case Reply.Unread(why, _) => assert(why.contains("count"), why)
      case other => fail(other.toString)
  }

  test("the bar: the lowest at which the answered are wrong at most eps") {
    val samples = Vector.fill(30)((5.0, true)) ++ Vector.fill(10)((3.0, true)) ++ Vector((1.0, false), (1.0, false))
    assertEquals(Bar.fit(samples, 0.05).margin, 3.0)
    assertEquals(Bar.fit(samples, 0.10).margin, 1.0)
    assertEquals(Bar.fit(Vector((9.0, false)), 0.05).margin, Double.PositiveInfinity)
    // five right answers are not a proof of 5%
    assertEquals(Bar.fit(Vector.fill(5)((1.0, true)), 0.05).margin, Double.PositiveInfinity)
  }

  test("a bar for each word: one that is often misread does not raise the others', too few samples never pass") {
    val samples = Vector.fill(30)(("tea", 1.0, true)) ++ Vector.fill(30)(("coffee", 9.0, false)) ++
      Vector.fill(5)(("juice", 9.0, true))
    val bar = Bar.perWord(samples, 0.05)
    assertEquals(bar.words, Map("tea" -> 1.0, "coffee" -> Double.PositiveInfinity, "juice" -> Double.PositiveInfinity))
    assert(bar.passes(Vector(Choice("item", "tea")), 2.0))
    assert(!bar.passes(Vector(Choice("item", "coffee")), 100.0))
    assert(!bar.passes(Vector(Choice("item", "water")), 100.0))
    answer(Read[Map[String, Int], (String, Int), Int, Weigh](installed, menu, "3 coffee", bar, "en")) match
      case Reply.Asked(_, hole, _) => assertEquals(hole.name, "item")
      case other => fail(other.toString)
  }

  test("calibrate reads the cases through the same effect") {
    val many = Vector.fill(20)(cases).flatten
    val bar = answer(Read.calibrate[Map[String, Int], (String, Int), Int, Weigh](installed, many, 0.05))
    assertEquals(bar.margin, 2.0)
  }

  test("routing is a reading: an organ, nobody, or unsure") {
    val organs = Vector[Attached](Attached(installed, menu, Bar(1.0)))
    def route(text: String, bar: Double) = answer(Route[Weigh](organs, text, Bar(bar)))
    route("3 coffee", 1.0) match
      case Route.Routed.To(o) => assertEquals(o.name, "till")
      case other => fail(other.toString)
    assertEquals(route("what is the weather", 0.5), Route.Routed.Nobody)
    assertEquals(route("what is the weather", 1.5), Route.Routed.Unsure(Vector(Route.none, "till")))
  }
