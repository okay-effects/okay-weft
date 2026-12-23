package weft.abilities

import okay.effects.json.Json
import weft.organs.door.Models

import java.nio.file.Files

/** one `solve` and one `teach` over the organs and the loop, no model: a reader that takes the option said */
class AbilitiesSuite extends munit.FunSuite:
  private final class Fake(rules: String) extends Models:
    def reader = "fake"
    def write(messages: Vector[Json], attempt: Int) = rules
    def score(messages: Vector[Json], options: Vector[String]) =
      val asked = messages.last("content").string.toLowerCase
      val question = asked.linesIterator.find(_.startsWith("question: ")).getOrElse(asked)
      val best = options.filter(o => question.contains(o.toLowerCase)).maxByOption(_.length)
        .orElse(options.find(Set("other", "pass")))
      options.map(o => if best.contains(o) then 1.0 else 0.0)

  private val cousins = "cousins: children of the siblings of a parent of the person\n" +
    "rel(X, Y) :- parent(P, Y), parent(G, P), parent(G, S), S != P, parent(S, X)."
  private var asked = Vector.empty[String]
  private def abilities(rules: String = cousins, loop: String = """{"answer": "42", "because": ["h1", "6 * 7"]}""") =
    Abilities(Files.createTempDirectory("abilities"), Fake(rules), t => { asked :+= t; Json.fromText(loop) })
  private def use(a: Abilities, tool: String, args: String) =
    (a.tools ++ a.managing).find(_.name == tool).get.call(Json.fromText(args))

  private val family = """[["parent","g","a"],["parent","g","b"],["parent","a","c"],["parent","b","d"]]"""
  private def example(of: String, expected: String) = s"""{"facts":$family,"of":"$of","expected":[$expected]}"""
  private val examples = Vector(example("c", "\"d\""), example("d", "\"c\""), example("g", ""), example("a", ""))
  private def lesson(es: Vector[String]) = s"""{"question":"Who are the cousins of c?","examples":[${es.mkString(",")}]}"""

  test("a task in words goes to the loop, one with facts to the domain told in them; both are said the same way"):
    val a = abilities()
    val prose = use(a, "solve", """{"task":"What is 6 * 7?"}""")
    assertEquals(prose.linesIterator.toVector, Vector("6 * 7", "SURE: exact", "ANSWER: 42"))
    val related = use(a, "solve", s"""{"task":"Who are the grandchildren of g?","facts":$family}""")
    assertEquals(related.linesIterator.toVector.map(_.takeWhile(_ != ':')), Vector("UNDERSTOOD", "SURE", "ANSWER"))
    assert(related.endsWith("ANSWER: c, d"), related)
    assertEquals(asked, Vector("What is 6 * 7?"))

  test("what cannot be answered is said, never guessed"):
    assert(use(abilities(loop = """{"exit":"no model fits"}"""), "solve", """{"task":"x"}""")
      .startsWith("CANNOT: no model fits"))
    val a = abilities()
    assert(use(a, "solve", s"""{"task":"Who are the cousins of c?","facts":$family}""").startsWith("CANNOT"))
    assert(use(a, "solve", """{"task":"Who likes c?","facts":[["likes","a","c"]]}""").contains("likes"))

  test("taught from examples, then answered as provisional until a person confirms"):
    val a = abilities()
    val question = s"""{"task":"Who are the cousins of c?","facts":$family}"""
    assert(use(a, "teach", lesson(examples)).startsWith("LEARNED: cousins"))
    val before = use(a, "solve", question)
    assert(before.contains(Sure.Provisional.say) && before.endsWith("ANSWER: d"), before)
    assert(use(a, "abilities", "{}").contains("waits to be confirmed: family/cousins"))
    use(a, "confirm", """{"ability":"family","relation":"cousins"}""")
    assert(use(a, "solve", question).contains(Sure.Read.say))

  test("too few examples, none empty, or rules that miss one: nothing is learned"):
    val a = abilities()
    assert(use(a, "teach", lesson(examples.take(3))).contains("4 different examples"))
    assert(use(a, "teach", lesson(Vector.fill(4)(examples.head))).contains("1 given"))
    assert(use(a, "teach", lesson(examples.take(2) ++ Vector(example("c", "\"d\"").replace("\"g\"", "\"h\""),
      example("d", "\"c\"").replace("\"g\"", "\"h\"")))).contains("expect nobody"))
    assert(use(abilities("x: y\nrel(X, Y) :- parent(X, Y)."), "teach", lesson(examples)).startsWith("NOT LEARNED"))

  test("a domain of new predicates is made when they are explained"):
    val a = abilities("boss: who the person reports to\nrel(X, Y) :- reports(Y, X).")
    def e(of: String, to: String) = s"""{"facts":[["reports","li","dana"],["reports","bo","li"]],"of":"$of","expected":[$to]}"""
    val four = Vector(e("li", "\"dana\""), e("bo", "\"li\""), e("dana", ""), e("nobody", "")).mkString(",")
    assert(use(a, "teach", s"""{"question":"the boss of li?","examples":[$four]}""").contains("say what reports means"))
    assert(use(a, "teach", s"""{"question":"the boss of li?","examples":[$four],
      "predicates":{"reports":"reports(A, B): A reports to B"}}""").startsWith("LEARNED: boss"))
    assert(use(a, "solve", """{"task":"Who is the boss of li?","facts":[["reports","li","dana"]]}""")
      .endsWith("ANSWER: dana"))

  test("sorting a message is a choice of two"):
    val any = Fake("")
    assert(Abilities.isTask("solve this", any.score))
    assert(!Abilities.isTask("fix the build", any.score))
