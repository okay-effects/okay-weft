package weft.abilities

import okay.effects.json.Json
import okay.scala3.{Pure, map, pure, run}
import weft.graph.loop.Ty
import weft.organs.door.Models

import java.nio.file.Files

/** one `solve` and one `teach` over the organs and the loop, no model: a reader that takes the option said */
class AbilitiesSuite extends munit.FunSuite:
  private final class Fake(rules: String) extends Models:
    def reader = "fake"
    def write(messages: Vector[Json], attempt: Int) = rules
    def score(messages: Vector[Json], options: Vector[String]) =
      val asked = messages.last("content").string.toLowerCase
      // the calculator, and what is wanted: told by the words of the message
      if options.contains("arithmetic") then
        val message = asked.stripSuffix(Calculator.which.toLowerCase).stripSuffix(Calculator.need.toLowerCase)
        val name = if message.contains(" parent ") then "family" else if message.contains("part:") then "arithmetic"
          else if message.contains("fix the build") then "none" else if message.contains("what date") then "dates"
          else "counting"
        return options.map(o => if o == name then 1.0 else 0.0)
      if options.contains("work") then return options.map(o =>
        if (o == "work") == asked.contains("write tests") then 1.0 else 0.0)
      if options.contains("none") then return options.map(o => if asked.contains("what is " + o) then 1.0 else 0.0)
      if options == Vector("all", "more") then
        return if asked.contains("explain") || asked.contains("advise") then Vector(0.0, 1.0) else Vector(1.0, 0.0)
      if options == Vector("yes", "no") then
        return if asked.contains("solve") then Vector(1.0, 0.0) else Vector(0.0, 1.0)
      val question = asked.linesIterator.find(_.startsWith("question: ")).getOrElse(asked)
      val best = options.filter(o => question.contains(o.toLowerCase))
        .maxByOption(o => (question.lastIndexOf(o.toLowerCase) + o.length, o.length)) // the last said, the longest
        .orElse(options.find(Set("other", "calculation")))
      options.map(o => if best.contains(o) then 1.0 else 0.0)

  private val cousins = "cousins: children of the siblings of a parent of the person\n" +
    "rel(X, Y) :- parent(P, Y), parent(G, P), parent(G, S), S != P, parent(S, X)."
  private var asked = Vector.empty[String]
  private var parts = "" // what the model lists as the parts of a message
  private var left = List.empty[String] // what it names as missing, one a time
  private var offered = List.empty[String]
  private var uses = Vector.empty[Use]
  override def beforeEach(c: BeforeEach): Unit = { asked = Vector.empty; parts = ""; left = Nil; uses = Vector.empty }
  private def abilities(rules: String = cousins,
      loop: String = """{"answer": "42", "because": ["h1", "6 * 7"], "by": "solver"}""") =
    Abilities(Files.createTempDirectory("abilities"), Fake(rules),
      (t, classes) => synchronized { asked :+= t; offered = classes; Json.fromText(loop) },
      (messages, ty) => ty match
        case Ty.Enum(options) =>
          val scores = Fake(rules).score(messages, options.toVector)
          options(scores.indexOf(scores.max))
        // what the message needs, in one reply: each field as its options are weighed
        case Ty.Record(fields) if fields.map(_._1) == List("calculator", "wants", "alone") =>
          Json.Obj(fields.toVector.collect { case (name, Ty.Enum(options)) =>
            val scores = Fake(rules).score(messages, options.toVector)
            name -> Json.Str(options(scores.indexOf(scores.max))) }).render
        case Ty.Record(fields) if fields.head._1 == "missing" => synchronized {
          val said = left.headOption.getOrElse("""{"missing":"nothing","calculator":"none","task":""}""")
          left = left.drop(1)
          said }
        case _ => parts, used = u => synchronized(uses :+= u), today = () => java.time.LocalDate.of(2026, 12, 23))
  private def use(a: Abilities, tool: String, args: String) =
    (a.tools ++ a.managing).find(_.name == tool).get.call(Json.fromText(args))

  private val family = """[["parent","g","a"],["parent","g","b"],["parent","a","c"],["parent","b","d"]]"""
  private def example(of: String, expected: String) = s"""{"facts":$family,"of":"$of","expected":[$expected]}"""
  private val examples = Vector(example("c", "\"d\""), example("d", "\"c\""), example("g", ""), example("a", ""))
  private def lesson(es: Vector[String]) =
    s"""{"question":"Who are the cousins of c?","examples":[${es.mkString(",")}]}"""

  test("a task in words goes to the loop, one with facts to the domain told in them; both are said the same way"):
    val a = abilities()
    val prose = use(a, "solve", """{"task":"What is 6 * 7?"}""")
    assertEquals(prose.linesIterator.toVector, Vector("6 * 7", s"SURE: ${Sure.Read.say}", "ANSWER: 42"))
    val related = use(a, "solve", s"""{"task":"Who are the grandchildren of g?","facts":$family}""")
    assertEquals(related.linesIterator.toVector.map(_.takeWhile(_ != ':')), Vector("UNDERSTOOD", "SURE", "ANSWER"))
    assert(related.endsWith("ANSWER: c, d"), related)
    assertEquals(asked, Vector("What is 6 * 7?"))

  test("an answer no solver proved is not told"):
    val said = use(abilities(loop = """{"answer":"42","because":[],"by":"model"}"""), "solve", """{"task":"x"}""")
    assert(said.startsWith("CANNOT") && !said.contains("42"), said)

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
    assert(use(a, "abilities", "{}").contains(": family/cousins"))
    assert(!(a.tools ++ a.managing).exists(_.name == "confirm"))   // a person's word, no tool
    assertEquals(a.taught.confirm("family/cousins"), "confirmed: family/cousins")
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
    def e(of: String, to: String) =
      s"""{"facts":[["reports","li","dana"],["reports","bo","li"]],"of":"$of","expected":[$to]}"""
    val four = Vector(e("li", "\"dana\""), e("bo", "\"li\""), e("dana", ""), e("nobody", "")).mkString(",")
    assert(use(a, "teach", s"""{"question":"the boss of li?","examples":[$four]}""").contains("say what reports means"))
    assert(use(a, "teach", s"""{"question":"the boss of li?","examples":[$four],
      "predicates":{"reports":"reports(A, B): A reports to B"}}""").startsWith("LEARNED: boss"))
    assert(use(a, "solve", """{"task":"Who is the boss of li?","facts":[["reports","li","dana"]]}""")
      .endsWith("ANSWER: dana"))

  test("which calculator: a long message is judged by its two ends, a short one whole"):
    assertEquals(Abilities.ends("a" * 6000), "a" * 6000)
    val long = "What does it cost? " + "x" * 30000 + " Answer in euros."
    val e = Abilities.ends(long)
    assert(e.startsWith("What does it cost?") && e.endsWith("Answer in euros."), e.take(40))
    assert(e.length < 6100, e.length)

  test("a message before the model: answered whole, its parts computed and told, or left"):
    def look(text: String, rules: String = "", by: String = "solver") =
      abilities(rules, s"""{"answer":"37","because":[],"by":"$by"}""").look(text)
    assertEquals(look("solve this"), Seen.Answer(s"SURE: ${Sure.Read.say}\nANSWER: 37"))
    assertEquals(offered, List("counting")) // the task is written in the forms of its calculator alone
    assertEquals(look("fix the build"), Seen.Nothing)
    assertEquals(look("write tests for the count"), Seen.Nothing) // its subject, and nothing to be told
    look("how many, and is it enough?") match
      case Seen.Findings(t) =>
        assert(t.contains("RESULT: 37") && !t.contains("ANSWER") && t.contains("The rest is yours"), t)
      case other => fail(other.toString)
    look("solve this", by = "model") match
      case Seen.Findings(t) => assert(t.startsWith("CANNOT") && !t.contains("37"), t)
      case other => fail(other.toString)
    // more is asked: a program written for it, run, and told with what it gave
    val source = "```python\nk = 37 + 5\nprint(\"k:\", k)\n```"
    look("part: why 37 times?", source) match
      case Seen.Computed(t) =>
        assert(t.contains("k = 37 + 5") && t.contains("PRINTED: k: 42") && t.contains("does not state: 5"), t)
      case other => fail(other.toString)
    assertEquals(look("part: why?", "NONE"), Seen.Nothing)
    assertEquals(look("part: why?", "```python\nprint(x)\n```"), Seen.Nothing) // it fails, twice

  private val loopCode =
    "\n```python\ni = 1\nn = 0\nwhile i < 1000:\n    i = i + i // 7 + 1\n    n = n + 1\nprint(n)\n```"

  test("a program in the message is run as it is, no model copying it: the value asked for chosen, or all told"):
    val a = abilities()
    assertEquals(a.look("solve: what is printed?" + loopCode),
      Seen.Answer("UNDERSTOOD: printed, the program given run exactly\nSURE: exact\nANSWER: 40"))
    a.look("part: why not 36?" + loopCode) match
      case Seen.Findings(t) =>
        assert(Vector("PRINTED: 40", "i = 1051, n = 40", "`while` went round 40 times").forall(t.contains), t)
      case other => fail(other.toString)
    assertEquals(asked, Vector.empty) // the loop was not needed

  test("every calculator's forms are the loop's, and every form but the escape has a calculator"):
    val used = Calculator.solvers.flatMap(_.classes)
    assertEquals(used.sorted, weft.graph.loop.Problem.classes.filter(_ != "other").sorted.toVector)

  test("a message that asks several things: each part put as a task, by its calculator; an invented number drops one"):
    def part(c: String, t: String) = s"""{"calculator":"$c","task":"$t"}"""
    parts = s"""{"first":${part("loan", "pay on 12000 at 6%?")},
      "others":[${part("subnet", "hosts of a /22?")},${part("loan", "pay on 13000 at 6%?")}]}"""
    val text = "12000 at 6%: what do I pay, how many hosts has a /22, and is it wise?"
    abilities().look(text) match
      case Seen.Computed(t) =>
        // computed at once, so in any order; told in the order of the message
        assertEquals(asked.toSet, Set("pay on 12000 at 6%?", "hosts of a /22?"))
        assert(t.indexOf("PART: pay on 12000") < t.indexOf("PART: hosts"), t)
        assert(t.startsWith("COMPUTED: 2 of") && t.contains("PART: hosts of a /22?\n") && t.contains("RESULT: 42"), t)
      case other => fail(other.toString)

  test("several values, all computed from all the message says, are the answer; one left out, or more asked, is not"):
    def one(t: String) = s"""{"first":{"calculator":"counting","task":"$t"},"others":[]}"""
    def look(message: String, task: String) = { parts = one(task); abilities().look(message) }
    val text = "Legs: 35 heads, 94 legs. How many hens and rabbits?"
    assertEquals(look(text, text), Seen.Answer(s"6 * 7\nSURE: ${Sure.Read.say}\nANSWER: 42"))
    // an only part is computed from the message itself, whatever the model put for it
    asked = Vector.empty
    look(s"$text At most 9 rabbits.", text)
    assertEquals(asked, Vector(s"$text At most 9 rabbits."))
    val explained = s"$text Explain it."
    assert(look(explained, explained).isInstanceOf[Seen.Computed]) // the values are there, the words are not
    // two parts, all that is asked: the model says them, and computes nothing
    parts = s"""{"first":{"calculator":"counting","task":"$text"},"others":[{"calculator":"loan","task":"$text"}]}"""
    val two = abilities().look(text) // not inside `assert`: it holds the suite, which the second part's thread asks for
    assert(two.isInstanceOf[Seen.Computed], two.toString)

  test("a plan made step by step: what is missing is named and computed until nothing is"):
    def step(missing: String, t: String, c: String = "counting") =
      s"""{"missing":"$missing","calculator":"$c","task":"$t"}"""
    val text = "Legs: 35 heads, 94 legs: how many hens? What are they worth at 7 each, and why?"
    parts = """{"first":{"calculator":"counting","task":"how many hens?"},"others":[]}"""
    val replies = Iterator.from(42) // a new value each time
    def plan(steps: String*) =
      asked = Vector.empty; left = steps.toList
      Abilities(Files.createTempDirectory("abilities"), Fake(""),
        (t, _) => { asked :+= t; Json.fromText(s"""{"answer":"${replies.next()}","because":[],"by":"solver"}""") },
        (_, ty) => ty match
          case Ty.Enum(_) => "more"
          case Ty.Record(fields) if fields.map(_._1).contains("wants") =>
            """{"calculator":"counting","wants":"result","alone":"no"}"""
          case Ty.Record(fields) if fields.head._1 == "missing" =>
            val said = left.headOption.getOrElse(step("nothing", "", "none")); left = left.drop(1); said
          case _ => parts).look(text)
    // 42 is of no one but the first step
    plan(step("their worth", "42 hens at 7 each?")) match
      case Seen.Computed(t) =>
        assertEquals(asked, Vector(text, "42 hens at 7 each?"))
        assert(t.contains("RESULT: 42") && t.contains("RESULT: 43") && t.contains("Every value"), t)
      case other => fail(other.toString)
    // a number the model worked out itself: the message and the values are given in place of its task
    assert(plan(step(": worth", "at 8 each?")).isInstanceOf[Seen.Computed])
    assert(asked.last.startsWith(text) && asked.last.endsWith("Find only this: worth"), asked.last)
    // a value is told with what it is
    plan(step("eggs", "at 7 each?"), step("worth", "at 8 each?"))
    assert("exactly:\n\\d+\neggs = \\d+\n".r.findFirstIn(asked.last).nonEmpty, asked.last)
    assert(plan(step(": nothing", "", "none")).isInstanceOf[Seen.Computed])
    assert(plan(step(":", "", "none")).isInstanceOf[Seen.Computed])
    // a task that comes again, a value no calculator gives: the model goes on from what there is
    assert(plan(step("worth", "at 7 each?"), step("worth", "at 7 each?")).isInstanceOf[Seen.Findings])
    assertEquals(asked.size, 2)
    assert(plan(step("the owner", "", "none")).isInstanceOf[Seen.Findings])
    // a long way is gone to its end, one with no end is not
    assert(plan((1 to 9).map(n => step(s"value $n", "at 7 each" + "?" * n))*).isInstanceOf[Seen.Computed])
    assertEquals(asked.size, 10)
    assert(plan((1 to 40).map(n => step(s"value $n", "at 7 each" + "?" * n))*).isInstanceOf[Seen.Findings])
    assertEquals(asked.size, Calculator.most)

  test("a plan whose steps give nothing new ends"):
    val text = "Legs: 35 heads, 94 legs: how many hens, and why?"
    parts = """{"first":{"calculator":"counting","task":"how many hens?"},"others":[]}"""
    left = (1 to 9).map(n => s"""{"missing":"m$n","calculator":"counting","task":"35${"?" * n}"}""").toList
    val seen = abilities().look(s"$text Explain it.")
    assert(seen.isInstanceOf[Seen.Findings], seen.toString)
    assertEquals(asked.size, 3) // 42 each time

  test("the parts are computed at once, kept in order, and one that fails fails them when all have ended"):
    val both = java.util.concurrent.CountDownLatch(2)
    val met = Abilities.atOnce(Vector(1 -> "a", 2 -> "b")) { (n, s) =>
      both.countDown(); (s * n, both.await(10, java.util.concurrent.TimeUnit.SECONDS)) }
    assertEquals(met, Vector("a" -> true, "bb" -> true))
    assertEquals(Abilities.atOnce(Vector.empty[(Int, Int)])(_ + _), Vector.empty)
    val ended = java.util.concurrent.atomic.AtomicBoolean(false)
    intercept[java.util.concurrent.CancellationException](Abilities.atOnce(Vector(1 -> 1, 2 -> 2)) { (n, _) =>
      if n == 1 then throw java.util.concurrent.CancellationException("the client is gone")
      Thread.sleep(50); ended.set(true) })
    assert(ended.get)

  test("what was computed before the model answers needs no teaching"):
    val a = abilities()
    parts = """{"first":{"calculator":"counting","task":"Legs: 3 of 5"},"others":[]}"""
    assert(a.look("Legs: 3 of 5, and what do you advise?").isInstanceOf[Seen.Computed])
    val said = use(a, "teach", lesson(examples))
    assert(said.startsWith("NOT NEEDED"), said)
    assert(use(abilities(), "teach", lesson(examples)).startsWith("LEARNED"))

  test("a calculator that could not be made for a message is not tried again in its turn"):
    // the model's reply holds no calculator: every making is refused
    parts = "{}"
    val a = abilities()
    val question = """{"question":"how far does it fly on the Moon?"}"""
    assertEquals(a.look("Fix the build, please"), Seen.Nothing)
    val first = use(a, "teach", question)
    assert(first.startsWith("NOT LEARNED") && first.contains("`compute`"), first)
    val again = use(a, "teach", """{"question":"the range of a throw on the Moon?"}""")
    assert(again.contains("was tried for this message already"), again)
    // a relation is still learned: it is another thing, and code tells what its examples lack
    assert(use(a, "teach", lesson(examples)).startsWith("LEARNED"))
    // a person, or an MCP client, asks for as many as they want
    val b = abilities()
    use(b, "teach", question)
    assert(!use(b, "teach", question).contains("tried for this message"))

  test("how a task was understood is said in words that can be checked"):
    val model = Json.fromText("""{"class":"memory-hierarchy","levels":[{"name":"L1","hitRate":0.95,"time":"1 ns"},
      {"name":"L2","hitRate":0.6,"time":"12 ns"}],"memoryTime":"80 ns","ask":{"what":"average time","kind":{}},
      "unused":[]}""")
    assertEquals(Abilities.shown(model, ""), "memory-hierarchy; levels: (name L1, hitRate 0.95, time 1 ns) " +
      "(name L2, hitRate 0.6, time 12 ns); memoryTime: 80 ns; asked: average time")
    // an address the model had to write and nobody stated
    val net = Json.fromText("""{"class":"subnet","address":"0.0.0.0","prefix":28,"ask":{"what":"how many hosts"}}""")
    assertEquals(Abilities.shown(net, "How many hosts in a /28?"), "subnet; prefix: 28; asked: how many hosts")
    val left = Json.fromText("""{"class": "counting", "length": 3, "ask": {"what": "ways"},
      "unused": [{"text": "22 speak Polish", "why": "no field"}, {"text": "guests", "why": "a word"}]}""")
    assertEquals(Abilities.shown(left, ""), "counting; length: 3; asked: ways; stated, not used: 22 speak Polish")
    assert(Abilities.shown(net, "How many hosts in 0.0.0.0/28?").contains("address: 0.0.0.0"))

  test("why no solver answered is told beside what a program computed"):
    val a = abilities("```python\nprint('n:', 2 * 3)\n```", """{"exit":"not the balance of a loan"}""")
    a.look("solve this") match
      case Seen.Computed(t) =>
        assert(t.contains("PRINTED: n: 6") && t.contains("SAID: not the balance"), t)
        // the value is there: the model is told to use it, and no calculator is made for it in this turn
        assert(t.endsWith("in the language of the message."), t)
        assert(use(a, "teach", """{"question":"solve this"}""").startsWith("NOT NEEDED"))
      case other => fail(other.toString)
    // only the day is known: the model computes on, nothing says that it is done
    abilities("NONE", """{"exit":"refused"}""").look("What date is it 3 weeks from today?") match
      case Seen.Findings(t) => assert(t.contains("Today is") && !t.contains("by hand"), t)
      case other => fail(other.toString)

  test("a number written another way is still the message's"):
    val stated = Programs.stated("$12,000 at 6% for 2.50 years")
    assert(Programs.numbers("a loan of 12000 at 0.06 or 6.0% for 2.5 years").subsetOf(stated), stated)
    assert(!Programs.numbers("13000").subsetOf(stated))
    assert(Programs.numbers("m = 6.417e23").subsetOf(Programs.stated("a mass of 6.417 × 10^23 kg")))
    assert(Programs.numbers("m = 6.417e23").subsetOf(Programs.stated("a mass of 6.417e23 kg")))

  test("a program's constants of physics are named, unit factors pass, and any other number of its own is told"):
    def told(source: String) = Programs.written("A mass of 5e20 kg. How long, in minutes?",
      (_, _) => s"```python\n$source\n```").get.found.drop(1)
    assertEquals(told("print(6.674e-11 * 5e20 / 60)"), Vector("Taken as known: the gravitational constant, 6.674e-11"))
    assertEquals(told("print(5e20 / 3600)"), Vector.empty)
    assertEquals(told("print(5e20 * 9.81 / 37)"), Vector("Taken as known: the gravity of the Earth, 9.81",
      "The program has numbers the message does not state: 37"))

  test("a value nobody stated is asked away once, and the program that assumes less is taken"):
    val room = "Walls of 54.6 m2 with windows, 10 m2 a litre: how much paint?"
    def ran(first: String, second: String) =
      var said = Vector.empty[String]
      val p = Programs.written(room, (ms, n) =>
        { said :+= ms.last("content").string; s"```python\n${if n == 1 then first else second}\n```" })
      (p.get.found.head, said.drop(1))
    val assumes = "windows = 3.5  # usual\nprint((54.6 - windows) / 10)"
    val (value, told) = ran(assumes, "print(54.6 / 10)")
    assertEquals(value, "PRINTED: 5.46")
    assert(told.head.contains("does not state windows = 3.5."), told.head)
    // no better, or it does not run: the first stays. A stated, a known or an inner number is no reason to ask
    assertEquals(ran(assumes, assumes)._1, "PRINTED: 5.11")
    assertEquals(ran(assumes, "print(x)")._1, "PRINTED: 5.11")
    val plain = "rate = 10\nhour = 60\nn = 5 * 3\nprint(54.6 / rate)"
    assertEquals(ran(plain, "print(1)"), ("PRINTED: 5.46", Vector.empty[String]))

  test("a task with two answers: that is the answer, and the model is not left to pick one"):
    val a = abilities("```python\nprint('nurse')\n```",
      s"""{"exit":"the facts allow nurse, pilot: ${weft.graph.loop.Solve.undecided}",""" +
        """"model":{"class":"assignment","people":["Ann","Bob"]}}""")
    a.look("solve this") match
      case Seen.Answer(t) =>
        assert(t.contains("ANSWER: the facts allow nurse, pilot") && t.contains("UNDERSTOOD: assignment"), t)
      case other => fail(other.toString)

  test("compute runs the model's own program, or says why not"):
    val a = abilities()
    def compute(p: String) = use(a, "compute", Json.obj("program" -> Json.Str(p)).render)
    assertEquals(compute("print('total:', sum(min(0.2 * 1.7**k, 10) for k in range(9)))").linesIterator.next(),
      "PRINTED: total: 29.645021259999996")
    assert(compute("print(open('x'))").startsWith("NOT RUN"))
    assert(compute("a=[1]\nb=a\nb.append(2)\nprint(a)").startsWith("NOT RUN"))

  test("relations told in words: the facts written down, those not in the words dropped, and said back"):
    val a = abilities("parent(Olga, Anna)\nparent(Anna, Vera)\nparent(Anna, Zoe)\nlikes(Olga, Vera)")
    val r = use(a, "solve",
      """{"task":"Olga is a parent of Anna, Anna of Vera. Question: who are the grandchildren of Olga?"}""")
    assertEquals(r.linesIterator.toVector.patch(2, Nil, 1), Vector("UNDERSTOOD: the grandchildren of Olga",
      "FROM: parent(Olga, Anna), parent(Anna, Vera)", "ANSWER: Vera"))
    assertEquals(asked, Vector.empty)

  test("a date that counts from today: the task is told what day it is, and the answer says so"):
    val now = "Today is 2026-12-23, a Wednesday"
    val said = use(abilities(), "solve", """{"task":"What date is it 3 weeks from today?"}""")
    assertEquals(asked, Vector("What date is it 3 weeks from today (2026-12-23)?"))
    assert(said.startsWith(s"$now, by this machine's clock\n") && said.endsWith("ANSWER: 42"), said)
    // no solver and no program: the model is told the day all the same
    val left = use(abilities(rules = "NONE", loop = """{"exit":"refused"}"""), "solve",
      """{"task":"What date is it 3 weeks from today?"}""")
    assert(left.contains(now), left)
    asked = Vector.empty
    val _ = use(abilities(), "solve", """{"task":"What date is 45 days after November 20, 2026?"}""")
    assertEquals(asked, Vector("What date is 45 days after November 20, 2026?"))
    val day = java.time.LocalDate.of(2026, 12, 23)
    Vector("Какой день недели будет послезавтра?" -> "Какой день недели будет послезавтра (2026-12-25)?",
      "Tomorrow or the day after tomorrow?" -> "Tomorrow (2026-12-24) or the day after tomorrow (2026-12-25)?",
      "Сколько дней с 3 марта 2026 до вчера" -> "Сколько дней с 3 марта 2026 до вчера (2026-12-22)",
      "What day is 5 May?" -> s"What day is 5 May?\n($now.)", "from 2026-01-02, nowhere" -> "from 2026-01-02, nowhere",
      // a day known by its name: the next, or the last after "since"
      "Сколько дней осталось до Нового года?" -> s"Сколько дней осталось до Нового года (2027-01-01)?\n($now.)",
      "How many days since New Year?" -> s"How many days since New Year (2026-01-01)?\n($now.)",
      "From today to Christmas Eve?" -> "From today (2026-12-23) to Christmas Eve (2026-12-24)?",
      "Ile dni do Nowego Roku?" -> s"Ile dni do Nowego Roku (2027-01-01)?\n($now.)",
      "Weekday of Christmas 2030?" -> s"Weekday of Christmas 2030?\n($now.)")
      .foreach((t, d) => assertEquals(Abilities.dated(t, day), d))

  test("used inside a running program, as a gateway uses it"):
    val a = abilities()
    val said = run(pure[Unit, Pure](()).map(_ => Vector(
      use(a, "solve", s"""{"task":"Who are the grandchildren of g?","facts":$family}"""),
      use(a, "teach", lesson(examples)), use(a, "solve", s"""{"task":"Who are the cousins of c?","facts":$family}"""))))
    assert(said(0).endsWith("ANSWER: c, d") && said(1).startsWith("LEARNED") && said(2).endsWith("ANSWER: d"), said)

  test("a name inflected is still in the text; one that is not is not"):
    assert(Abilities.says("У Анны дочь Вера", "Анна") && Abilities.says("внуки Ольги", "Ольга"))
    assert(!Abilities.says("У Анны дочь Вера", "Андрей") && !Abilities.says("Anna has Vera", "Ann"))

  test("each use is counted: the message, the calculator, how it ended; what is switched off is not offered"):
    val root = Files.createTempDirectory("usage")
    val a = abilities()
    def ways = uses.map(u => (u.calculator, u.how, u.end))
    assertEquals(a.look("Fix the build."), Seen.Nothing)
    assertEquals(ways, Vector(("", Use.How.Message, Use.End.Nothing)))
    uses = Vector.empty
    use(a, "solve", """{"task":"How many ways are there?"}""")
    use(a, "compute", """{"program":"print(1)"}""")
    use(a, "compute", """{"program":"val x = 1"}""")
    assertEquals(ways, Vector(("counting", Use.How.Asked, Use.End.Answered),
      ("compute", Use.How.Asked, Use.End.Answered),
      ("compute", Use.How.Asked, Use.End.Refused)))

    val kept = Usage(root)
    uses.foreach(u => kept.add(u.copy(client = "opencode@abc")))
    assertEquals(kept.all, uses.map(_.copy(client = "opencode@abc")))
    // another process adds a line, and half of one
    Usage(root).add(uses.head)
    Files.writeString(root.resolve("usage.jsonl"), "{\"at\":", java.nio.file.StandardOpenOption.APPEND)
    assertEquals(kept.all.size, 4)

    a.taught.switch("counting", on = false)
    assert(!a.calculators.exists(_.name == "counting"))
    def entry(name: String) = a.overview(kept.all)("calculators").list.find(_("name").string == name).get
    assertEquals(entry("counting")("state").string, "off")
    assertEquals(entry("counting")("usage")("uses"), Json.num(2L))
    assertEquals(entry("compute")("usage")("refused"), Json.num(1L))
    assertEquals(entry("compute")("usage")("days").list.last, Json.num(2L))
    assertEquals(entry("beam")("usage")("uses"), Json.num(0L))
    a.taught.switch("counting", on = true)
    assert(a.calculators.exists(_.name == "counting"))
