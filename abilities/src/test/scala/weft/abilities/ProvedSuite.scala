package weft.abilities

import okay.effects.json.Json
import okay.scala3.{Pure, map, pure, run}
import weft.graph.loop.Ty
import weft.organs.door.Models

import java.nio.file.Files

/** a task of conditions answered by the solver that proves it; the model is a script */
class ProvedSuite extends munit.FunSuite:
  private def reading(givens: (String, String)*)(ask: String) =
    s"""{"unknowns": [{"name": "a", "meaning": "Ann's age", "kind": "integer"},
      {"name": "b", "meaning": "Ben's age", "kind": "integer"}], "givens": [${givens.map((q, s) =>
        s"""{"quote": "$q", "says": "$s"}""").mkString(", ")}], "ask": {"kind": "find", "says": "$ask"}}"""
  private val text = "Ann and Ben are 30 together. Ann is 4 older. How old is Ann?"
  private val right = reading("are 30 together" -> "a + b = 30", "Ann is 4 older" -> "a = b + 4")("a")
  private def proved(replies: String*) =
    val it = Iterator.continually(replies).flatten
    Proved((_, _, _, _) => it.next())

  test("proved: the answer, the conditions it was proved from, and how the words were understood"):
    proved(right).solve(Task(text)) match
      case Reply.Answered(understood, because, answer, Sure.Read) =>
        assertEquals(answer, "a = 17 (Ann's age)")
        assert(understood.contains("a + b = 30") && understood.contains("a: Ann's age"), understood)
        assert(because.exists(_.contains("are 30 together")), because)
      case other => fail(other.toString)

  test("the answer is told as a value: of a largest or smallest with what reaches it, of a fraction worked out"):
    def answer(kind: String, ask: String, number: String, givens: (String, String)*) =
      val r = reading(givens*)(ask).replace("\"find\"", s"\"$kind\"").replace("\"integer\"", s"\"$number\"")
      proved(r).solve(Task(text)) match
        case Reply.Answered(_, because, a, _) => a -> because
        case other => fail(other.toString)
    val sum = "are 30 together" -> "a + b = 30"
    val (most, how) = answer("max", "a", "integer", sum, "Ann is 4 older" -> "b >= 4")
    assertEquals(most, "a = 26 (Ann's age)")
    assert(how.contains("reached at a = 26, b = 4"), how)
    assertEquals(answer("min", "a", "integer", sum, "Ann is 4 older" -> "a >= b + 4")._1, "a = 17 (Ann's age)")
    assertEquals(answer("max", "a - b", "integer", sum, "Ann is 4 older" -> "b >= 4")._1,
      "a - b = 22 (a: Ann's age, b: Ben's age)")
    assertEquals(answer("find", "a", "real", sum, "Ann is 4 older" -> "a = 4*b + b")._1, "a = 25 (Ann's age)")
    assertEquals(answer("find", "a", "real", sum, "Ann is 4 older" -> "a = 4*b + 2*b")._1, "a = 180/7 (Ann's age)")
    assertEquals(answer("find", "a", "integer", sum, "Ann is 4 older" -> "a*b = 224")._1,
      "a = 16 or a = 14 (Ann's age)")

  test("a meaning in another language than the task: the task's own question stands beside the value"):
    val asked = "Ане и Бену вместе 30. Аня старше на 4. Сколько лет Ане?"
    val read = reading("вместе 30" -> "a + b = 30", "старше на 4" -> "a = b + 4")("a")
    def answer(reply: String) = proved(reply).solve(Task(asked)) match
      case Reply.Answered(_, _, a, _) => a
      case other => fail(other.toString)
    assertEquals(answer(read), "a = 17 (Сколько лет Ане?)")
    assertEquals(answer(read.replace("Ann's age", "возраст Ани")), "a = 17 (возраст Ани)")

  test("inside a running program, as a gateway uses it"):
    val said = run(pure[Unit, Pure](()).map(_ => proved(right).solve(Task(text)).text))
    assert(said.endsWith("ANSWER: a = 17 (Ann's age)"), said)

  test("never a guess: conditions that contradict, several answers without end, a reply that is no reading"):
    def cannot(replies: String*) = proved(replies*).solve(Task(text)) match
      case Reply.Cannot(why) => why
      case other => fail(other.toString)
    val no = reading("are 30 together" -> "a + b = 30", "Ann is 4 older" -> "a = b + 3")("a")
    // two different things said of Ann: no answer, and told as what was proved, with the conditions
    proved(no).solve(Task(text)) match
      case p @ Reply.Partly(how, found, sure) =>
        assertEquals((how, sure), (Proved.nothing, Sure.Read))
        assert(found.exists(_.contains("a = b + 3")), found.toString)
        assert(!p.text.contains("ANSWER") && !p.text.contains("CANNOT"), p.text)
      case other => fail(other.toString)
    assert(cannot(reading("are 30 together" -> "a + b = 30", "Ann is 4 older" -> "a >= b + 4")("a")).nonEmpty)
    assert(cannot("I think it is 17").contains("could not be read"))

  test("nobody waits any more: the search stops in the middle, and the next one is not stopped"):
    var calls = 0
    final class Gone extends RuntimeException
    intercept[Gone](Proved((_, _, _, _) => right, () => { calls += 1; if calls > 5 then throw Gone() })
      .solve(Task(text)))
    assertEquals(calls, 6)
    assert(proved(right).solve(Task(text)).text.endsWith("a = 17 (Ann's age)"))

  test("two tasks at once, each on its own thread"):
    val said = java.util.concurrent.ConcurrentHashMap[Int, String]()
    val ts = (0 to 3).map(k => Thread(null, () => said.put(k, proved(right).solve(Task(text)).text), "", 16 << 20))
    ts.foreach(_.start()); ts.foreach(_.join())
    assert((0 to 3).forall(k => said.get(k).endsWith("ANSWER: a = 17 (Ann's age)")), said)

  test("offered only where there is a model to read with, and used as any calculator"):
    object NoModel extends Models:
      def reader = ""
      def write(messages: Vector[Json], attempt: Int) = "no program"
      def score(messages: Vector[Json], options: Vector[String]) = options.map(_ => 0.0)
    var uses = Vector.empty[Use]
    def abilities(solver: Option[Proved]) = Abilities(Files.createTempDirectory("proved"), NoModel,
      (_, _) => Json.obj(), (_, ty) => ty match
        case Ty.Enum(options) => options.find(_ == "conditions").getOrElse("none")
        case _ => "", used = u => uses :+= u, proved = solver)
    assert(!abilities(None).calculators.contains(Calculator.conditions))
    val a = abilities(Some(proved(right)))
    assert(a.calculators.contains(Calculator.conditions))
    val said = a.tools.find(_.name == "solve").get.call(Json.obj("task" -> Json.Str(text)))
    assert(said.endsWith("ANSWER: a = 17 (Ann's age)"), said)
    assertEquals(uses.map(u => (u.calculator, u.end)), Vector(("conditions", Use.End.Answered)))
    a.taught.switch("conditions", on = false)
    assert(!a.calculators.contains(Calculator.conditions))
