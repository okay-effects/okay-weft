package weft.steps

import java.util.concurrent.atomic.AtomicInteger
import okay.effects.json.Json

/** A MEASURE, not a test: prose tasks made for this file, the answer of each by brute force here, never shown to the
 * solver. `sbt "steps/Test/runMain weft.steps.Bench [plain] [names…]"`; plain: the model alone, asked for the
 * numbers */
object Bench:
  /** `answers`: every answer, each its numbers in the order asked */
  final case class Case(name: String, text: String, answers: () => List[List[Int]])
  private def r(a: Int, b: Int) = (a to b).toList

  val cases: List[Case] = List(
    Case(
      "pens",
      "A shop sells pens in packs of 7 and packs of 11. Olha bought 12 packs and got exactly 104 pens. How many " +
        "packs of 7 and how many packs of 11 did she buy?",
      () => for a <- r(0, 12); b <- r(0, 12) if a + b == 12 && 7 * a + 11 * b == 104 yield List(a, b)
    ),
    Case(
      "remainders",
      "A gardener has fewer than 100 bulbs. Planted 5 to a row, 3 are left over; planted 7 to a row, 4 are " +
        "left over; planted 3 to a row, none is left over. How many bulbs does the gardener have?",
      () => r(0, 99).filter(n => n % 5 == 3 && n % 7 == 4 && n % 3 == 0).map(List(_))
    ),
    Case(
      "digits",
      "In a two-digit number the tens digit is 2 more than the units digit, and the number is 7 times the sum of " +
        "its digits. What is the tens digit and what is the units digit? Give every possibility.",
      () => for t <- r(1, 9); u <- r(0, 9) if t == u + 2 && 10 * t + u == 7 * (t + u) yield List(t, u)
    ),
    Case(
      "squares",
      "The product of two consecutive positive integers is 182. What is the smaller one?",
      () => r(1, 200).filter(n => n * (n + 1) == 182).map(List(_))
    ),
    Case(
      "ages",
      "Ira is 4 times as old as her son Max. In 6 years she will be 3 years less than 3 times as old as Max will be " +
        "then. How old is Ira and how old is Max now?",
      () => for i <- r(0, 120); m <- r(0, 60) if i == 4 * m && i + 6 == 3 * (m + 6) - 3 yield List(i, m)
    ),
    Case(
      "tickets",
      "Tickets cost 9 euro for an adult and 4 euro for a child. A group paid 78 euro in all, and there were more " +
        "children than adults. How many adults and how many children were there? Give every possibility.",
      () => for a <- r(0, 9); c <- r(0, 20) if 9 * a + 4 * c == 78 && c > a yield List(a, c)
    ),
    Case(
      "rectangle",
      "The sides of a rectangle are whole numbers of metres. Its area is 84 square metres and its perimeter is " +
        "38 metres. What are its longer side and its shorter side?",
      () => for a <- r(1, 84); b <- r(1, a) if a * b == 84 && 2 * (a + b) == 38 yield List(a, b)
    ),
    Case(
      "shelves",
      "A carpenter makes stools and tables. A stool takes 2 hours and 3 boards, a table takes 5 hours and 4 boards. " +
        "There are 34 hours and 33 boards. What is the largest number of pieces of furniture the carpenter can make?",
      () => List(List((for s <- r(0, 20); t <- r(0, 20) if 2 * s + 5 * t <= 34 && 3 * s + 4 * t <= 33 yield s + t).max))
    ),
    Case(
      "three",
      "Three different positive integers add up to 15. The largest is twice the smallest, and the middle one is odd. " +
        "What are the three numbers, from the smallest to the largest? Give every possibility.",
      () =>
        for a <- r(1, 15); b <- r(a + 1, 15); c <- r(b + 1, 15) if a + b + c == 15 && c == 2 * a && b % 2 == 1
        yield List(a, b, c)
    ),
    Case(
      "impossible",
      "Taras paid exactly 50 euro in notes of 5 and of 20 euro, using 6 notes. How many notes of 5 and how many " +
        "notes of 20 did he use?",
      () => for a <- r(0, 6); b <- r(0, 6) if a + b == 6 && 5 * a + 20 * b == 50 yield List(a, b)
    ),
    Case(
      "parking",
      "On a car park there are cars with 4 wheels, motorcycles with 2 wheels and trikes with 3 wheels: 20 vehicles " +
        "with 61 wheels in all. There are twice as many cars as motorcycles. How many cars, motorcycles " +
        "and trikes are there?",
      () =>
        for c <- r(0, 20); m <- r(0, 20); t <- r(0, 20) if c + m + t == 20 && 4 * c + 2 * m + 3 * t == 61 && c == 2 * m
        yield List(c, m, t)
    ),
    Case(
      "remainders3",
      "A clerk has between 1 and 1000 forms. Put 7 to a folder, 5 are left over; 11 to a folder, 3 are left over; " +
        "13 to a folder, 8 are left over. How many forms does the clerk have?",
      () => r(1, 1000).filter(n => n % 7 == 5 && n % 11 == 3 && n % 13 == 8).map(List(_))
    ),
    Case(
      "profit",
      "A workshop makes lamps and vases. A lamp needs 3 hours and 2 kg of clay, a vase needs 4 hours and 5 kg of " +
        "clay. There are 50 hours and 47 kg of clay. A lamp brings 5 euro, a vase brings 8 euro. What is the " +
        "largest number of euro the workshop can earn with whole lamps and vases?",
      () =>
        val earned = for a <- r(0, 20); b <- r(0, 20) if 3 * a + 4 * b <= 50 && 2 * a + 5 * b <= 47 yield 5 * a + 8 * b
        List(List(earned.max))
    ),
    Case(
      "coins",
      "A purse holds 12 coins, of 3, 5 and 9 crowns, worth 60 crowns together. At least one coin of each kind is " +
        "there. How many coins of 3, of 5 and of 9 crowns are there? Give every possibility.",
      () =>
        for a <- r(1, 12); b <- r(1, 12); c <- r(1, 12) if a + b + c == 12 && 3 * a + 5 * b + 9 * c == 60
        yield List(a, b, c)
    ),
    Case(
      "cubes",
      "The difference of the squares of two positive integers is 45. What are the larger and the smaller? Give every " +
        "possibility.",
      () => for a <- r(1, 100); b <- r(1, a) if a * a - b * b == 45 yield List(a, b)
    )
  )

  private val url = sys.env.getOrElse("WEFT_STEPS_URL", "http://127.0.0.1:8090/v1")
  private val name = sys.env.getOrElse("WEFT_STEPS_MODEL", "mlx-community/Qwen4-35B-A3B-oQ4e-mtp")

  /** the answers a run gives, each its numbers; None: it gives none */
  private def given_(run: Run, asked: Int): Option[Set[List[Int]]] = run.outcome match
    case Outcome.Impossible(_, _) => Some(Set.empty)
    case Outcome.Solved(a, es, _, _) =>
      val sets = a.split(" or ").toList.map(o => raw"-?\d+(?=$$|\)| and)".r.findAllIn(o).map(_.toInt).toList)
      Some(sets.map(_.takeRight(asked)).toSet)
    case _ => None

  private def plain(c: Case, tokens: AtomicInteger): Option[Set[List[Int]]] =
    // free to reason as it likes, no grammar: held to one, it wrote an empty reasoning and an empty list
    val reply = Main.send(url, name, tokens)(
      "Solve the task. Think step by step and check your result. End with one line \"ANSWERS: \" and a JSON list of " +
        "every possible answer, each the list of the numbers asked, in the order asked: ANSWERS: [[1, 2], [3, 4]]. " +
        "No answer is possible: ANSWERS: []",
      c.text,
      6000
    )
    println(reply.takeRight(400))
    raw"ANSWERS:[\s*]*(\[.*\])".r.findAllMatchIn(reply).toList.lastOption
      .flatMap(m => scala.util.Try(Json.fromText(m.group(1))).toOption).collect { case Json.Arr(xs) =>
        xs.collect { case Json.Arr(ns) => ns.collect { case Json.Num(n) => n.toInt }.toList }.toSet
      }

  def main(args: Array[String]): Unit =
    val alone = args.contains("plain")
    val names = args.filterNot(_ == "plain").toSet
    var right, wrong, none = 0
    for c <- cases if names.isEmpty || names(c.name) do
      val want = c.answers().toSet
      val tokens = AtomicInteger(0)
      val t0 = System.nanoTime()
      println(s"=== ${c.name}")
      val got: Either[String, Option[Set[List[Int]]]] =
        try
          if alone then Right(plain(c, tokens))
          else
            Main.solve(c.text, Model(Main.chat(url, name, tokens), println), 25, println).map { r =>
              println(Main.told(r)); given_(r, want.headOption.fold(0)(_.length))
            }
        catch case e: Exception => Left(e.toString)
      val verdict = got match
        case Right(Some(x)) if x == want => { right += 1; "RIGHT" }
        case Right(Some(x)) => { wrong += 1; s"WRONG: $x, not $want" }
        case Right(None) => { none += 1; "NO ANSWER" }
        case Left(why) => { none += 1; s"NO ANSWER: $why" }
      println(f"--- ${c.name}: $verdict  ${(System.nanoTime() - t0) / 1e9}%.0f s, ${tokens.get} tokens")
    println(s"right $right, wrong $wrong, no answer $none")
