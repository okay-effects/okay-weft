package weft.steps

import java.util.concurrent.atomic.AtomicInteger
import okay.effects.json.Json
import weft.graph.loop.Ty

/** A MEASURE, not a test: prose tasks made for this file, the answer of each by brute force here, never shown to the
 * solver. `sbt "steps/Test/runMain weft.steps.Bench [plain] [hard] [names…]"`; hard: only those from
 * "nineteen" on; plain: the model alone, asked for the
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
    ),
    // harder: many answers, or a tempting wrong one
    Case(
      "nineteen",
      "A three-digit number is 19 times the sum of its digits, and its digits are all different. What are its " +
        "hundreds, tens and units digits? Give every possibility.",
      () =>
        for
          h <- r(1, 9); t <- r(0, 9); u <- r(0, 9)
          if 100 * h + 10 * t + u == 19 * (h + t + u) && h != t && t != u && h != u
        yield List(h, t, u)
    ),
    Case(
      "crates",
      "A lorry carries crates of 17 kg and crates of 23 kg, 1000 kg in all exactly. How many of each does it carry? " +
        "Give every possibility: first the crates of 17 kg, then those of 23 kg.",
      () => for a <- r(0, 60); b <- r(0, 60) if 17 * a + 23 * b == 1000 yield List(a, b)
    ),
    Case(
      "stamps",
      "Stamps are sold at 7, 12 and 17 cents. A letter needs exactly 163 cents of stamps. What is the smallest " +
        "number of stamps that can be put on it?",
      () =>
        val n = for a <- r(0, 23); b <- r(0, 13); c <- r(0, 9) if 7 * a + 12 * b + 17 * c == 163 yield a + b + c
        List(List(n.min))
    ),
    Case(
      "products",
      "Two positive integers, the first smaller than the second: their product added to their sum gives 71, and " +
        "their product multiplied by their sum gives 880. What are they?",
      () => for a <- r(1, 80); b <- r(a + 1, 80) if a * b + a + b == 71 && a * b * (a + b) == 880 yield List(a, b)
    ),
    Case(
      "sumsquares",
      "The squares of two positive integers add up to 325, and the first is smaller than the second. What are the " +
        "two numbers? Give every possibility.",
      () => for a <- r(1, 18); b <- r(a + 1, 18) if a * a + b * b == 325 yield List(a, b)
    ),
    Case(
      "workshop",
      "A workshop makes chairs, desks and lamps. A chair takes 3 hours, 4 boards and 1 bolt; a desk 7 hours, 9 " +
        "boards and 5 bolts; a lamp 2 hours, 1 board and 4 bolts. There are 40 hours, 47 boards and 31 bolts. A " +
        "chair brings 11 euro, a desk 27 and a lamp 8. What is the largest number of euro it can earn?",
      () =>
        val earned =
          for
            c <- r(0, 13); d <- r(0, 5); l <- r(0, 7)
            if 3 * c + 7 * d + 2 * l <= 40 && 4 * c + 9 * d + l <= 47 && c + 5 * d + 4 * l <= 31
          yield 11 * c + 27 * d + 8 * l
        List(List(earned.max))
    ),
    Case(
      "parity",
      "Fifteen boxes hold 3, 5 or 7 balls each, and there are 60 balls in all. How many boxes of 3, of 5 and of 7 " +
        "are there? Give every possibility.",
      () =>
        for a <- r(0, 15); b <- r(0, 15); c <- r(0, 15) if a + b + c == 15 && 3 * a + 5 * b + 7 * c == 60
        yield List(a, b, c)
    ),
    Case(
      "soldiers",
      "A company has between 200 and 900 soldiers. In rows of 9, 4 are left over; in rows of 10, 7 are left over; in " +
        "rows of 4, 1 is left over. How many soldiers are there? Give every possibility.",
      () => r(200, 900).filter(n => n % 9 == 4 && n % 10 == 7 && n % 4 == 1).map(List(_))
    ),
    // harder still: more to go through than one likes to write down
    Case(
      "sum1105",
      "The squares of two positive integers add up to 1105, and the first is smaller than the second. What are the " +
        "two numbers? Give every possibility.",
      () => for a <- r(1, 34); b <- r(a + 1, 34) if a * a + b * b == 1105 yield List(a, b)
    ),
    Case(
      "sons",
      "The ages of three brothers, in years, are positive integers. Multiplied they give 360, added they give 23. " +
        "How old are they, from the youngest to the oldest (two may be of one age)? Give every possibility.",
      () => for a <- r(1, 23); b <- r(a, 23); c <- r(b, 23) if a * b * c == 360 && a + b + c == 23 yield List(a, b, c)
    ),
    Case(
      "purse",
      "Twenty coins, each of 2, 5, 10 or 25 crowns, are worth 125 crowns together, with at least one of each kind. " +
        "How many are there of 2, of 5, of 10 and of 25 crowns? Give every possibility.",
      () =>
        for
          a <- r(1, 20); b <- r(1, 20); c <- r(1, 12); d <- r(1, 5)
          if a + b + c + d == 20 && 2 * a + 5 * b + 10 * c + 25 * d == 125
        yield List(a, b, c, d)
    ),
    Case(
      "van",
      "A van takes at most 53 kg and 41 litres. A box of tea weighs 5 kg, fills 7 litres and brings 13 euro; a box " +
        "of coffee weighs 8 kg, fills 5 litres and brings 17 euro; a box of sugar weighs 11 kg, fills 4 litres and " +
        "brings 21 euro. What is the largest number of euro one van can bring, with whole boxes?",
      () =>
        val brought =
          for a <- r(0, 5); b <- r(0, 6); c <- r(0, 4) if 5 * a + 8 * b + 11 * c <= 53 && 7 * a + 5 * b + 4 * c <= 41
          yield 13 * a + 17 * b + 21 * c
        List(List(brought.max))
    ),
    Case(
      "weights",
      "Weights of 6, 10 and 15 grams are put on a scale, any number of each, to make exactly 209 grams. What is the " +
        "largest number of weights that can be on the scale?",
      () =>
        val n = for a <- r(0, 34); b <- r(0, 20); c <- r(0, 13) if 6 * a + 10 * b + 15 * c == 209 yield a + b + c
        List(List(n.max))
    ),
    Case(
      "thirteen",
      "A three-digit number is 13 times the sum of its digits. What are its hundreds, tens and units digits? Give " +
        "every possibility.",
      () =>
        for h <- r(1, 9); t <- r(0, 9); u <- r(0, 9) if 100 * h + 10 * t + u == 13 * (h + t + u) yield List(h, t, u)
    )
  )

  private val url = sys.env.getOrElse("WEFT_STEPS_URL", "http://127.0.0.1:8090/v1")
  private val name = sys.env.getOrElse("WEFT_STEPS_MODEL", "mlx-community/Qwen4-35B-A3B-oQ4e-mtp")

  /** the answers a run gives, each its numbers in the order asked; None: it gives none */
  /** TASKS NOBODY MADE FOR THIS SOLVER, a file of lines of JSON, `each` of them drawn by the seed: GSM8K (`question`,
   * `answer` that ends in "#### 18") and MATH (`problem`, `answer`, `subject`, `level`). Taken are those whose answer is
   * a whole number, of MATH levels 4 and 5 with no drawing, no geometry and no precalculus: said beforehand, none is
   * put aside after a look at it */
  private def foreign(file: String, seed: Int, each: Int): List[Case] =
    val all = scala.io.Source.fromFile(file, "UTF-8").getLines().toList.map(Json.fromText).flatMap { j =>
      def s(k: String) = j.field(k).collect { case Json.Str(x) => x }.getOrElse("")
      val text = s("question") + s("problem")
      val level = j.field("level").collect { case Json.Num(n) => n.toInt }
      val fits = level.forall(_ >= 4) && !text.contains("[asy]") && !Set("Geometry", "Precalculus")(s("subject"))
      s("answer").split("####").last.trim.replace(",", "").toIntOption.filter(_ => fits).map(text -> _)
    }
    val set = java.io.File(file).getName.takeWhile(_.isLetter)
    scala.util.Random(seed).shuffle(all).take(each).zipWithIndex.map { case ((text, n), i) =>
      Case(s"$set-${i + 1}", text, () => List(List(n)))
    }

  private def given_(run: Run, ask: Ask): Option[Set[List[Int]]] = run.outcome match
    case Outcome.Contradictory(_, _) => Some(Set.empty)
    case Outcome.Determined(Answer.Yes(_)) => Some(Set(List(1)))
    case Outcome.Determined(Answer.No(_)) => Some(Set(List(0)))
    case Outcome.Determined(Answer.Values(a, es, _, _)) => Some(ask match
        case Ask.Find(names) => es.map(e =>
            val at = e.split(", ").map(_.split(" = ")).filter(_.length == 2).map(p => p(0) -> p(1).toIntOption.getOrElse(-999999)).toMap
            names.map(at)
          ).toSet
        case _ => Set(List(raw"-?\d+".r.findAllIn(a.replaceAll(raw"^(-?\d+) <= .*", "$1")).toList.last.toInt)))
    case _ => None

  /** an answer given without the line asked for: in a box, or the last line a bare number; the answer is what counts */
  private def elsewhere(reply: String): Option[String] =
    raw"\\boxed\{([-\d,\s]+)\}".r.findAllMatchIn(reply).toList.lastOption.map(_.group(1))
      .orElse(reply.trim.linesIterator.toList.lastOption.filter(_.matches(raw"-?\d+")))
      .map(ns => s"[[$ns]]")

  private def plain(c: Case, tokens: AtomicInteger): Option[Set[List[Int]]] =
    val yesNo = Reasoned.yesNo(c.name.takeWhile(_ != '-'))
    val reply =
      Main.alone(url, name, tokens)(c.text + (if yesNo then " (For yes answer the number 1, for no 0.)" else ""))
    println(reply.takeRight(400))
    Main.answers(reply.replaceAll(raw"\bANS\w*S:", "ANSWERS:")).orElse(elsewhere(reply))
      // a fraction where whole numbers are asked for is an answer, and a wrong one
      .map(_.replaceAll(raw"-?\d+\s*/\s*\d+", "-999999"))
      .flatMap(a => scala.util.Try(Json.fromText(a)).toOption).collect { case Json.Arr(xs) =>
        // one number asked: [18] is what [[18]] is
        xs.collect {
          case Json.Arr(ns) => ns.collect { case Json.Num(n) => n.toInt }.toList
          case Json.Num(n) => List(n.toInt)
        }.toSet
      }.map(said =>
        // several numbers asked, one answer, written without the inner brackets: [34, 135, 145]
        val flat = Main.answers(reply).map(raw"-?\d+".r.findAllIn(_).map(_.toInt).toList).getOrElse(Nil)
        if said.forall(_.length == 1) && c.answers().exists(a => a.length > 1 && a.length == flat.length) then Set(flat)
        else
        // and so is [[230, 734]], for [[230], [734]]
        if c.answers().exists(_.length == 1) then said.flatMap(_.map(List(_))) else said
      )

  /** THE MODEL AS A JUDGE OF CASES (`Worlds`): the readings that give the right answer, each condition's worlds put to
   * the model. What it says otherwise there is a false alarm */
  private def worlds(c: Case): Unit =
    val tokens = AtomicInteger(0)
    val model = Model(Main.chat(url, name, tokens), short = Main.short(url, name, tokens))
    val read = model.read(c.text)
    val right = read.flatMap(t => Steps.of(t).map(_.solve(_ => (Move.Drop, ""), 1, plain = true)).map(given_(_, t.ask)))
      .exists(_.contains(c.answers().toSet))
    val before = tokens.get
    val t0 = System.nanoTime()
    println(s"=== ${c.name}\n${c.text}")
    for r <- read; t = r.copy(givens = Worlds.together(r)); g <- t.givens do
      val ws = Worlds.of(t, g)
      if ws.nonEmpty then
        val said = model.judged(t, g, ws)
        val odd = ws.zip(said).filter((w, s) => s != Some(w.holds))
        println(s"${if right then "RIGHT" else "OTHER"} ${c.name}: ${ws.length} worlds, unknown " +
          s"${odd.count(_._2.isEmpty)}, otherwise ${odd.count(_._2.nonEmpty)}: ${g.says} <- \"${g.quote}\"")
        odd.foreach((w, s) => println(s"    ${w.values.map((n, x) => s"$n = $x").mkString(", ")}: the condition " +
          s"${w.holds}, the words ${s.fold("unknown")(_.toString)}"))
    println(f"--- ${c.name}: ${(System.nanoTime() - t0) / 1e9}%.0f s, ${tokens.get - before} tokens")

  /** THE FORMS a reading can be asked for in, compared by the first reading alone. grammar: as the solver asks;
   * first: a list as its first item and the rest, so it cannot be empty; free: no grammar, the form told in words */
  private def form(way: String, tokens: AtomicInteger): (String, String, Ty, Double) => String = way match
    case "free" => (system, user, _, _) =>
        val said = Main.send(url, name, tokens)(
          system + "\n\nReply with JSON alone, in this form:\n{\"unknowns\": [{\"name\": \"p\", \"meaning\": \"...\", " +
            "\"kind\": \"integer\"}], \"givens\": [{\"quote\": \"...\", \"says\": \"p = 7\"}], " +
            "\"ask\": {\"kind\": \"find\", \"says\": \"p\"}}",
          user,
          2500
        )
        said.slice(said.indexOf('{').max(0), said.lastIndexOf('}') + 1)
    case "first" => (system, user, shape, free) =>
        val Ty.Record(fs) = shape: @unchecked
        val asked = Ty.Record(fs.map {
          case (k, Ty.Many(t)) => k -> Ty.Record(List("first" -> t, "more" -> Ty.Many(t)))
          case f => f
        })
        Json.fromText(Main.chat(url, name, tokens)(system, user, asked, free)) match
          case Json.Obj(gs) => Json.obj(gs.toList.map {
              case (k, o) if fs.toMap.get(k).exists(_.isInstanceOf[Ty.Many]) =>
                k -> Json.Arr(o.field("first").toVector ++
                  o.field("more").collect { case Json.Arr(xs) => xs }.getOrElse(Vector.empty))
              case f => f
            }*).render
          case _ => ""
    case _ => Main.chat(url, name, tokens)
  private def firsts(c: Case, way: String): Unit =
    val tokens = AtomicInteger(0)
    val t0 = System.nanoTime()
    // short-…: the words on what changes left out
    val by = form(way.stripPrefix("short-"), tokens)
    def words(s: String) =
      if way.startsWith("short-") then s.replaceAll("(?s)- WHAT CHANGES.*?(?=STATEMENTS)", "") else s
    val read = scala.util.Try(Model((s, u, t, f) => by(words(s), u, t, f), println).first(c.text, 1)).toEither.left.map(_.toString).flatten
    val ms = (System.nanoTime() - t0) / 1e9
    val got = read.flatMap(t =>
      println(Model.show(t))
      scala.util.Try(Steps.of(t).map(_.solve(_ => (Move.Drop, ""), 1, plain = true)).map(given_(_, t.ask)))
        .toEither.left.map(_.toString).flatten)
    val verdict = got match
      case Right(Some(x)) if x == c.answers().toSet => "RIGHT"
      case Right(Some(x)) => s"WRONG: $x, not ${c.answers()}"
      case Right(None) => "NO ANSWER: read, not solved"
      case Left(w) => s"NO ANSWER: $w"
    println(f"--- ${c.name}: ${verdict.replace('\n', ' ')}  $ms%.0f s, ${tokens.get} tokens")

  def main(args: Array[String]): Unit =
    val alone = args.contains("plain")
    // reason: with a seed, tasks of `Reasoned`; harder: of `Harder`
    // file=tasks.jsonl: tasks of others (`foreign`)
    // seed=3 each=5 part=1/3: random tasks (Unseen) instead of the ones here; every third of them, from the first
    def set(k: String) = args.collectFirst { case a if a.startsWith(s"$k=") => a.drop(k.length + 1) }
    val modes = Set("plain", "hard", "list", "reason", "harder", "worlds")
    val names = args.filterNot(a => modes(a) || a.contains("=")).toSet
    var right, wrong, none, ownRight, ownWrong = 0
    val from = set("seed") match
      case Some(seed) =>
        val each = set("each").fold(4)(_.toInt)
        val all =
          if set("file").isDefined then foreign(set("file").get, seed.toInt, each)
          else if args.contains("reason") then Reasoned.cases(seed.toInt, each)
          else if args.contains("harder") then Harder.cases(seed.toInt, each)
          else Unseen.cases(seed.toInt, each)
        set("part").map(_.split("/").map(_.toInt)).fold(all) { p =>
          all.zipWithIndex.collect { case (c, i) if i % p(1) == p(0) - 1 => c }
        }
      case None => if args.contains("hard") then cases.dropWhile(_.name != "nineteen") else cases
    for c <- from if names.isEmpty || names(c.name) || names(c.name.takeWhile(_ != '-')) do
      val want = c.answers().toSet
      val tokens = AtomicInteger(0)
      val t0 = System.nanoTime()
      println(s"=== ${c.name}\n${c.text}")
      if args.contains("list") then println(want)
      else if args.contains("worlds") then worlds(c)
      else if set("form").isDefined then firsts(c, set("form").get)
      else
        val got: Either[String, Option[Set[List[Int]]]] =
          try
            if alone then Right(plain(c, tokens))
            else
              val model = Model(Main.chat(url, name, tokens), println, Main.thinking(url, name, tokens))
              model.read(c.text).flatMap(t =>
                def freely = Main.alone(url, name, tokens)(c.text)
                Main.solve(t, model, 25, println, freely).map { r =>
                  println(Main.told(r)); given_(r, t.ask)
                }
              )
          catch case e: Exception => Left(e.toString)
        val verdict = got match
          case Right(Some(x)) if x == want => { right += 1; "RIGHT" }
          case Right(Some(x)) => { wrong += 1; s"WRONG: $x, not $want" }
          case other =>
            none += 1
            // not proved: the model's own answer, marked
            val own = if alone then None else scala.util.Try(plain(c, tokens)).toOption.flatten
            if own.contains(want) then { ownRight += 1 }
            else if own.isDefined then ownWrong += 1
            val said = if own.contains(want) then ", its own unproved one RIGHT"
            else own.fold("")(x => s", its own unproved one WRONG: $x, not $want")
            s"NO ANSWER$said${other.left.toOption.fold("")(": " + _)}"
        println(f"--- ${c.name}: $verdict  ${(System.nanoTime() - t0) / 1e9}%.0f s, ${tokens.get} tokens")
    println(s"right $right, wrong $wrong, no answer $none (its own unproved ones: right $ownRight, wrong $ownWrong)")
