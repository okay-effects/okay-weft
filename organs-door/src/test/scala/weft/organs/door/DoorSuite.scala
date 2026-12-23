package weft.organs.door

import okay.effects.json.Json

import java.nio.file.Files

class DoorSuite extends munit.FunSuite:
  /** a reader that takes the option the question says, else `other`; an author that says what it is told */
  private final class Fake(answers: Vector[String]) extends Models:
    var written = 0
    def reader = "fake"
    def score(messages: Vector[Json], options: Vector[String]): Vector[Double] =
      val text = messages.last.field("content").map(_.string).getOrElse("")
      val question = text.linesIterator.find(_.startsWith("Question: ")).get.drop(10).toLowerCase
      // the longest option said: «grandchildren» says «children» too
      val best = options.filter(o => question.contains(o.toLowerCase)).maxByOption(_.length)
      val said = options.map(best.contains)
      options.zip(said).map((o, yes) => if yes then 4.0 else if o == "other" && !said.contains(true) then 2.0 else 0.0)
    def write(messages: Vector[Json], attempt: Int): String =
      written += 1
      answers(math.min(attempt, answers.size) - 1)

  private def door(answers: String*) = Door(Files.createTempDirectory("organs"), Fake(answers.toVector))
  private def call(d: Door, tool: String, args: String): Json =
    val (text, bad) = d.call(tool, Json.fromText(args))
    assert(!bad, text)
    Json.fromText(text)

  private def of(j: Json, key: String) = j.field(key).map(_.string).getOrElse("")
  private def list(j: Json, key: String) = j.field(key).map(_.list.toVector.map(_.string)).getOrElse(Vector.empty)

  private val facts = """[["parent","Olga","Anna"],["parent","Olga","Boris"],["parent","Anna","Vera"],
    ["parent","Boris","Egor"]]"""

  test("a question is read and answered from the facts given, and said back") {
    val r = call(door(), "organ_ask", s"""{"question":"Who are the grandchildren of Olga?","facts":$facts}""")
    assertEquals((of(r, "state"), of(r, "understood")), ("answered", "the grandchildren of Olga"))
    assertEquals(list(r, "answer"), Vector("Egor", "Vera"))
  }

  private val example = """{"facts":[["parent","g","a"],["parent","g","b"],["parent","a","c"],["parent","b","d"]],
    "of":"c","expected":["d"]}"""
  private val cousins = "**name:** cousins\n**meaning:** children of the siblings of a parent of the person\n" +
    "cousins(X, Y) :- parent(P, Y), parent(G, P), parent(G, S), S != P, parent(S, X)."

  test("what no word covers is said so, grown from examples, and then answered") {
    val d = door("cousins: who\ncousins(X, Y) :- parent(X, Y).", cousins)
    val ask = s"""{"question":"Who are the cousins of Vera?","facts":$facts}"""
    assertEquals(of(call(d, "organ_ask", ask), "state"), "not_understood")
    val grown = call(d, "organ_grow", s"""{"question":"Who are the cousins of Vera?","examples":[$example]}""")
    assertEquals((of(grown, "state"), of(grown, "relation")), ("grown", "cousins"))
    assertEquals(grown.field("tries").map(_.int), Some(2)) // the first rules did not give the example
    assertEquals(list(call(d, "organ_ask", ask), "answer"), Vector("Egor"))
  }

  test("a relation already there is not written again, and an author may refuse") {
    val d = door("NONE")
    val known = call(d, "organ_grow", """{"question":"who bore c?","examples":[
      {"facts":[["parent","a","c"]],"of":"c","expected":["a"]}]}""")
    assertEquals((of(known, "state"), of(known, "relation")), ("known", "parents"))
    val none = call(d, "organ_grow", """{"question":"who likes c?","examples":[
      {"facts":[["parent","a","c"]],"of":"c","expected":["z"]}]}""")
    assertEquals(of(none, "state"), "refused")
  }

  test("an organ of the agent's own facts, with its own rules") {
    val d = door()
    call(d, "organ_define", """{"organ":"team","about":"a team","base":{"reports":"reports(A, B): A reports to B"},
      "relations":[{"word":"reports","meaning":"who reports to the person","rules":"rel(X, Y) :- reports(X, Y)."}]}""")
    val r = call(d, "organ_ask",
      """{"organ":"team","question":"the reports of dana-k?","facts":[["reports","li","dana-k"]]}""")
    assertEquals(list(r, "answer"), Vector("li"))
    val (why, bad) = d.call("organ_define", Json.fromText(
      """{"organ":"team","base":{},"relations":[{"word":"x","rules":"reports(X, Y) :- reports(Y, X)."}]}"""))
    assert(bad && why.contains("may not define"), why)
  }

  test("a calibrated organ answers only the words whose cases hold, the rest are unsure") {
    val d = door()
    val cases = Vector.fill(25)(s"""{"facts":$facts,"question":"the children of Olga","relation":"children"}""")
    val r = call(d, "organ_calibrate", s"""{"cases":[${cases.mkString(",")}]}""")
    assertEquals(list(r, "answers"), Vector("children"))
    assertEquals(of(call(d, "organ_ask", s"""{"question":"the children of Olga","facts":$facts}"""), "state"), "answered")
    assertEquals(of(call(d, "organ_ask", s"""{"question":"the parents of Vera","facts":$facts}"""), "state"), "unsure")
  }
