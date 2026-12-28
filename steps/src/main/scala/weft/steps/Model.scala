package weft.steps

import okay.effects.json.Json
import weft.graph.loop.Ty

/** WHAT ASKS A LANGUAGE MODEL: to read a task into conditions (twice, the second time not told of the first), and to
 * propose the next step. `ask` is the model: the system's words, the user's, the type its reply is a value of
 * (as JSON), how freely it is to choose (its temperature) => the reply.
 * `think`: the same model with no form asked of its reply; `short`: so too, for a short work to judge */
final class Model(ask: (String, String, Ty, Double) => String, log: String => Unit = _ => (),
    think: (String, String) => String = (_, _) => "", short: (String, String) => String = (_, _) => ""):
  import Model.*

  /** the task read, both readings agreeing; or why not */
  def read(text: String): Either[String, Task] =
    first(text).flatMap { a =>
      log("reading 1:\n" + show(a))
      settle(a, again(a), 2, Nil, Nil)
    }.map(parts).flatMap(consistent).flatMap(t =>
      // asked about once already, and read so again: a right proof of it would be a wrong answer
      Reading.beyond(t).headOption.fold(Right(t))(why => Left(s"the answer could not be one: $why")))

  /** what contradicts itself in whole numbers alone: the kind of the quantities that would not be whole, asked apart.
   * The readings have it from each other, and keep to it when asked to look again */
  private def parts(t: Task): Task =
    val are = Reading.pieces(t).filter { u =>
      val reply = ask(kindWords, s"TASK:\n${t.text}\n\nTHE QUANTITY: ${u.name}, ${u.meaning}", kindShape, 0)
      scala.util.Try(Json.fromText(reply).field("kind").exists(_.string.contains("measure"))).getOrElse(false)
    }
    if are.nonEmpty then log(s"not a count, and may be no whole number: ${are.map(_.name).mkString(", ")}")
    Reading.parted(t, are)

  /** CONDITIONS THAT CONTRADICT EACH OTHER are a task with no answer, or a slip two readings share: looked for once,
   * and what is found counts only if a reading not told of it says the same. An outvoted reading that contradicts
   * itself is no doubt of one that does not */
  private def consistent(t: Task): Either[String, Task] =
    if !Reading.contradicts(t, t.givens) then
      val (clash, others) = t.others.partition(Reading.contradicts(t, _))
      // unless it says all the settled one does and more: then the settled one left out what does not fit
      if clash.exists(Reading.within(t, t.givens, _)) then
        Left("the task's reading is not settled: with all that was read its conditions contradict each other")
      else Right(t.copy(others = others))
    else
      log("the conditions contradict each other: read once more")
      def same(a: Task, b: Task) = Reading.compare(a, b).exists(_.isEmpty)
      val mended = attempt(
        readingWords,
        s"TASK:\n${t.text}\n\nUse exactly these unknowns:\n${unknowns(t)}\n\nThis reading was made:\n${show(t)}\n" +
          "Its conditions contradict each other, so nothing could be the answer. Go through them one by one: does " +
          "each say what its words say, and go on from the right quantity? Write it again, corrected, or the same if " +
          "the task really has no answer.",
        2
      )(j => Changes.over(task(t.text, j), t))
      mended match
        case Right(m) if !same(m, t) =>
          log("mended:\n" + show(m))
          again(t) match
            case Right(b) if same(b, m) => Right(m)
            case Right(b) if same(b, t) => Right(t)
            case _ => Left("the task's reading is not settled: read one way its conditions contradict each other")
        case _ => Right(t)

  private def attempt(system: String, user: String, tries: Int, ofIt: Task => List[String] = Reading.doubts)(
      make: Json => Task): Either[String, Task] =
    def go(n: Int, said: String, doubted: Boolean): Either[String, Task] =
      val reply = ask(system, user + said, taskShape, if said == Model.nothing then 0.7 else 0)
      val made =
        scala.util.Try(make(Json.fromText(reply))).toEither.left.map {
          case e: Changes.Unclear => e.getMessage
          case e => s"not the JSON asked for: ${e.getMessage}"
        }
      // the last time a quote not of the text is let be: right readings were lost for "(implied: not negative)"
      val wrong = made.fold(List(_), if n <= 1 then Reading.unread else Reading.faults)
      val doubts = if doubted || wrong.nonEmpty then Nil else made.fold(_ => Nil, ofIt)
      if doubts.nonEmpty then
        log(s"reading doubted: ${doubts.mkString("; ")}")
        go(
          1,
          s"\n\nYour last reading was:\n$reply\nLook again at this: ${doubts.mkString("; ")} Write it again, " +
            "corrected, or the same if it is right.",
          doubted = true
        ).orElse(made)
      else if wrong.isEmpty then made
      else
        log(s"reading refused: ${wrong.mkString("; ")}")
        if n <= 1 then Left(s"the task could not be read: ${wrong.mkString("; ")}")
        // shown its own empty lists it writes them again: asked anew, not as likely as before
        else if made.exists(t => t.unknowns.isEmpty || t.givens.isEmpty) then go(n - 1, Model.nothing, doubted)
        else
          go(
            n - 1,
            s"\n\nYour last reading was:\n$reply\nIt is wrong in this: ${wrong.mkString("; ")}. Write it again.",
            doubted
          )
    go(tries, "", doubted = false)

  private def first(text: String): Either[String, Task] =
    attempt(readingWords, s"TASK:\n$text", 3, t => Reading.clash(t) ++ Reading.doubts(t))(task(text, _))

  /** a second reading over the same unknowns, the first's conditions not shown */
  private def again(a: Task): Either[String, Task] =
    attempt(readingWords, s"TASK:\n${a.text}\n\nUse exactly these unknowns:\n${unknowns(plain(a))}", 3)(j =>
      Changes.over(task(a.text, j), a)
    )

  private def plain(t: Task) = t.copy(unknowns = t.unknowns.filterNot(u => Changes.is(u.name)))

  private def settle(one: Task, two: Either[String, Task], left: Int, before: List[List[Given]],
      asked: List[Ask]): Either[String, Task] =
    two.flatMap(b =>
      // the one may tell of more changes than the other
      val a = Changes.over(one.copy(unknowns = b.unknowns), one)
      Reading.compare(a, b).flatMap { ds =>
        if ds.isEmpty then { log("reading 2 says the same"); Right(among(a, before, asked)) }
        else
          val differ = ds.map(d =>
            s"- only reading ${if d.byFirst then 1 else 2} says: ${d.says}" +
              d.example.fold("")(e => s"  (${e} fits the other reading and breaks this)")
          ).mkString("\n")
          log(s"reading 2 differs:\n${show(b)}\n$differ")
          if Reading.agree(a, b) then { log("and gives the same answer"); Right(among(a, before, asked)) }
          else if left <= 0 then Left(s"the task's reading is not settled:\n$differ")
          else
            val c = attempt(
              readingWords,
              s"TASK:\n${a.text}\n\nUse exactly these unknowns:\n${unknowns(a)}\n\nTwo readings " +
                s"were made and they differ:\nREADING 1\n${show(a)}\nREADING 2\n${show(b)}\n" +
                s"WHERE THEY DIFFER\n$differ\n\n" +
                "For each difference ask: does the text allow the example? Then write the right conditions.",
              2
            )(j => Changes.over(task(a.text, j), a))
            // the third agrees with one of the two: two of three; otherwise it is compared with a fresh one
            c.flatMap { c =>
              def same(x: Task) = Reading.compare(c, x).exists(_.isEmpty)
              val others = before ++ List(a, b).filterNot(same).map(_.givens)
              if same(a) || same(b) then
                log("settled:\n" + show(c))
                Right(among(c, others, asked ++ List(a.ask, b.ask)))
              else settle(c, again(c), left - 1, others, asked ++ List(a.ask, b.ask))
            }
      }
    )

  /** the settled reading, with what the others leave in doubt. Another QUESTION than its own: one more reading, not
   * told of the others, must ask what it asks (to prove the right thing of a wrong question is a wrong answer) */
  private def among(settled: Task, others: List[List[Given]], asked: List[Ask]): Task =
    val kept = others.map(Reading.repaired(_, settled))
    if kept != others then log("a reading that lost a number it quotes: that condition as settled, the rest as it said")
    val differ = asked.filterNot(Reading.asksToo(settled, _)).distinct
    val doubted =
      if differ.isEmpty then Nil
      else
        val agreed = again(settled).exists(t => Reading.asksToo(settled, t.ask))
        log(s"the question was read otherwise: ${differ.map(Reading.ask).mkString("; ")}; one more reading " +
          (if agreed then "asks what is settled" else "does not settle it"))
        if agreed then Nil else differ
    settled.copy(others = kept, asks = doubted)

  /** A CONDITION'S WORDS judged in cases of numbers, the condition itself not shown: are they true there? None: the
   * case does not say enough. (What the condition says of the same cases is `World.holds`.) No form is asked of the
   * reply: held to one the model wrote an empty list */
  def judged(t: Task, at: Given, worlds: List[Worlds.World]): List[Option[Boolean]] =
    val meant = t.unknowns.map(u => u.name -> u.meaning).toMap
    val cases = worlds.zipWithIndex.map((w, i) =>
      s"CASE ${i + 1}: ${w.values.map((n, x) => s"$n = $x").mkString(", ")}").mkString("\n")
    val about = worlds.flatMap(_.values.map(_._1)).distinct.map(n => s"$n: ${meant.getOrElse(n, "")}").mkString("\n")
    val reply = short(caseWords, s"TASK:\n${t.text}\n\nNUMBERS\n$about\n\nTHE WORDS: \"${at.quote}\"\n\n$cases")
    val said = verdict.findAllMatchIn(reply).map(m => m.group(1).toInt -> m.group(2).toLowerCase).toMap
    worlds.indices.toList.map(i => said.get(i + 1).filter(_ != "unknown").map(_ == "yes"))

  /** THE DRAFT: the task solved as the model would, freely, nothing of it checked: a plan for the steps, and no fact */
  def draft(t: Task): String =
    val d = think(draftWords, s"TASK:\n${t.text}\n\nThe task as conditions:\n${show(t)}").trim
    if d.nonEmpty then log(s"draft:\n$d")
    d

  /** the proposer; `draft`: what it is shown of its own first thoughts */
  def propose(draft: String = ""): Proposer = view =>
    // the same step proposed again and again: the likeliest reply is the one already refused
    val stuck = view.turns.reverse.takeWhile(t => t.verdict == Steps.Again).length
    val freely = math.min(1.0, 0.5 * stuck)
    val reply = ask(stepWords, drafted(draft) + viewed(view), moveShape, freely)
    val j = scala.util.Try(Json.fromText(reply)).getOrElse(Json.obj())
    def s(k: String) = j.field(k).collect { case Json.Str(x) => x }.getOrElse("")
    val says = view.task.ask match
      case Ask.Prove(_) | Ask.Decide(_) => Statement.unquantified(s("says"))
      case _ => s("says")
    val move = s("do") match
      case "claim" => Move.Claim(says)
      case "cases" => Move.Cases(says.replaceAll("\\bcase\\s+([(\\w])", "$1"))
      case "suppose" => Move.Suppose(says)
      case "conclude" => Move.Conclude(says)
      case "try" => Move.Try(says)
      case "drop" => Move.Drop
      case "answer" => Move.Answer(says)
      case other => Move.Claim(says)
    (move, s("why"))

object Model:
  private val nothing = "\n\nStart with the list of the unknowns: it cannot be empty, and neither can the conditions."

  private val language =
    """STATEMENTS are written so: x + 2*y = 12; 3*x <= 10; x != y; 1 <= x <= 9; n mod 5 = 2; 3 | n (3
divides n); n is even; joined by "and", "or", "not", "->"; two with "->" apart:
(x = 1 -> y >= 5); (x = 2 -> y = 0). "If there is any x, then at least 3 of y": x > 0 -> y >= 3. Only the unknowns' names, numbers, + - * ( ) and division by
a number, max(a, b, ...), min(a, b, ...), abs(a - b). Say in these words what they are for: between(b, a, c) (b is
between a and c; "not between": not between(b, a, c)), distinct(a, b, c), exactly 2 of (p, q, r), at least 1 of (p, q),
at most 1 of (p, q) with statements p, q, r; p <-> q (p exactly when q; of an
unknown that is 0 or 1, a <-> q says a = 1 exactly when q; a statement that is itself "if c then not d":
a <-> (c -> not d));
groups(p, q, r; one, two, three) (groups of p, q and r members that may
overlap; one, two, three: how many are in exactly 1, 2, 3 of them: "12 sing, 9 dance and 7 act; how many do exactly
two?" is groups(12, 9, 7; one, two, three), find two). No division by an unknown (multiply it
out), no other functions, no words, no new names: not "n = 7*k + 2 for some k" but n mod 7 = 2. A remainder of a
sum in brackets: (n^2 + 3*n) mod 7 = 2. A statement about any numbers is written without
"for all": x*x + y*y >= 2*x*y."""

  /** Written as the grammar of the reply has it, with no space between its parts: after an example with spaces the model
   * began a list so, was not let to, and wrote "]", an empty list, in 16 readings of 36 */
  private val example =
    """{"unknowns":[{"name":"p","meaning":"...","kind":"integer"}],"givens":[{"quote":"...","says":"p = 7"}],""" +
      """"ask":{"kind":"find","says":"p"}}"""

  private val readingWords =
    s"""You turn a task into exact conditions. Do NOT solve it and do not say its answer.
- unknowns: every quantity the conditions speak of, not only the one asked for; one whose number the text gives has a
  name here too, and a condition that gives it (price = 700). A short name (one word), its meaning with its
  unit if it has one, and whether it is an integer (a count of things is) or a real number. No condition may use a name
  or a word that is not here.
- givens: one condition for each thing the text says, with the exact words of the text it comes from (copied, not
  changed), and the statement. Also what the words imply: a count is not negative, a digit is from 0 to 9, a leading
  digit is not 0, "different" numbers differ. Say nothing the text does not say or imply: an integer can be negative
  and of any size unless the words say otherwise. A quote whose
  condition another one already has gets an empty statement. No remarks in a statement. An order the words give (the
  largest, the middle one, the smallest) is a condition: a < b and b < c.
- ask: "find" (says: only the names asked, separated by commas: a, b; where an expression is asked about, give it a
  name: an unknown s, a condition s = a^3 + b^3, find s; "what remainder": a condition r = (...) mod 5, find r),
  "prove" or "decide" (says: the statement; decide: only where the text asks for yes or no; "what can it be" is find),
  "max" or "min" (says: the expression alone: 2*x + y).
- WHAT CHANGES in the course of the text (spent, given away, the next day) keeps its one name, and a condition says the
  change, in the order of the text: c := c - 4 (from here on c is what is left); moved(c/5 + 3, c -> a) where c gives a
  that much. A condition speaks of what a quantity is at that place. In "ask", of a quantity that changes, say which:
  start(c), what it was before any change, or now(c), what it is at the end: "how many had each at the start?" is
  find start(a), start(b).
$language

Reply with JSON alone, in this form:
$example
Write it on one line, with no spaces outside the strings."""

  private val kindWords =
    """You are given a task and one quantity of it. Say what kind of quantity it is. Do NOT solve the task.
- "count": a number of things or people, of which there cannot be a half (guests, tables, tickets, whole days off).
- "measure": a time, a length, a weight, a volume, a speed, a price, a share, an average: there can be a part of it.
Reply with JSON alone: {"kind":"count"} or {"kind":"measure"}"""
  private val kindShape: Ty = Ty.Record(List("kind" -> Ty.Enum(List("count", "measure"))))

  private val caseWords =
    """You are given a task, some words of it, and cases of numbers. Of each case say whether THE WORDS are true in it:
"yes", "no", or "unknown" where they speak of a number the case does not give. Do NOT solve the task, and judge by these
words alone: a case may break other words of the task, and is still "yes" if it does not break these. An integer may be
negative where the words do not forbid it.
Reply with one line for each case: its number, the words worked out with its numbers, very short, then the verdict:
1: 20 - 20/4 = 15, not 14 -> no
2: Eve 3, between 1 and 5 -> yes"""
  private val verdict = raw"(?im)^\W*(?:case\s+)?(\d+)\W.*\b(yes|no|unknown)\W*$$".r

  private val stepWords =
    s"""You solve a task ONE SMALL STEP at a time. Nobody knows the answer. A judge checks each step: it becomes a
known fact only if it is proved from what is known.
Reply with "why" (one or two sentences: what you see and what you try), "do" and "says" (a statement):
- claim: something that follows from the known facts. Small steps: the judge must find the proof.
- cases: "a or b or c", which must cover everything. A case where what is asked is proved closes by itself. Each
  case is then its own branch; one that contradicts itself is closed by the judge.
- suppose: something to see where it leads; a contradiction proves its opposite.
- conclude: what the open branch comes to; "a contradiction" if it is impossible. A case that leaves one value for
  everything asked closes by itself.
- try: a statement; you are shown small examples that fit it and everything known. They prove nothing and show
  where to look.
- drop: leave a supposition.
- answer: only when it follows from the known facts. It must be ALL the answers: "x = 5", or "x = 1 or x = 4"
  ("x = 2 and y = 3" for several unknowns). For the largest or smallest: the number. For "prove" and "decide": the
  statement.
For the largest: take the best example so far, of value N, and claim "expression <= N" FIRST, before any cases. An
example against it has a greater value: claim that one next. When the claim is proved, answer N. For the smallest
the same with >=.
"does not follow" comes with an example that fits everything known: look at it. "not proved" means: take a smaller step.
Never repeat a step that was refused.
Something always at least 0: write it as a sum of squares and claim that equation, denominators multiplied out; the
judge knows that a square is not negative. Something about a remainder: cases by the unknown's remainders.
$language"""

  private val draftWords =
    """Solve the task. Reason as you like, and check your arithmetic. Then end with a section "PLAN": the shortest
chain of statements about the unknowns that leads from the conditions to the answer, one on a line, each following from
the conditions and the lines before it, and last the whole answer. Where there are cases, say which. For a largest or
smallest value: the example that reaches it, and why nothing is better."""

  private def drafted(d: String): String =
    if d.isEmpty then ""
    else
      s"YOUR DRAFT (nobody checked it, it may be wrong; take its steps one by one, and leave it where the judge " +
        s"shows it wrong)\n${d.takeRight(4000)}\n\n"

  val taskShape: Ty = Ty.Record(List(
    "unknowns" -> Ty.Many(Ty.Record(List(
      "name" -> Ty.Text,
      "meaning" -> Ty.Text,
      "kind" -> Ty.Enum(List("integer", "real"))
    ))),
    "givens" -> Ty.Many(Ty.Record(List("quote" -> Ty.Text, "says" -> Ty.Text))),
    "ask" -> Ty.Record(List("kind" -> Ty.Enum(List("find", "prove", "decide", "max", "min")), "says" -> Ty.Text))
  ))
  val moveShape: Ty = Ty.Record(List(
    "why" -> Ty.Text,
    "do" -> Ty.Enum(List("claim", "cases", "suppose", "conclude", "try", "drop", "answer")),
    "says" -> Ty.Text
  ))

  def task(text: String, j: Json): Task =
    def s(x: Json, k: String): String =
      x.field(k).collect { case Json.Str(t) => t.trim }.getOrElse(sys.error(s"no \"$k\""))
    def l(k: String): List[Json] =
      j.field(k).collect { case Json.Arr(xs) => xs.toList }.getOrElse(sys.error(s"no \"$k\""))
    val a = j.field("ask").getOrElse(sys.error("no \"ask\""))
    val says = s(a, "says")
    val any = Statement.unquantified(says)
    // an empty statement: the quote's condition is in another one
    val givens = l("givens").map(g => Given(s(g, "quote"), s(g, "says")))
      .filterNot(_.says.matches("(?i)\\(?(empty|none)?\\)?"))
    val unknowns = l("unknowns").map(u => Unknown(s(u, "name"), s(u, "meaning"), s(u, "kind") == "integer"))
    val asks = unknowns.map(_.name).flatMap(n => List(n, s"start($n)", s"now($n)"))
    // a quantity asked for that has no name, "find now(b) + now(j)", is given one
    val sum = says.stripPrefix("find ").trim
    val unnamed = (s(a, "kind") == "find" || says.startsWith("find ")) && sum.exists("+-*/".contains(_)) &&
      !sum.exists("=,;".contains(_)) && !unknowns.exists(_.name == Changes.asked)
    val whole = !sum.contains("/") && unknowns.forall(_.integer)
    val last = Reading.sentences(text).last
    val made = Changes.told(Task(
      text,
      if unnamed then unknowns :+ Unknown(Changes.asked, "what is asked", whole) else unknowns,
      if unnamed then givens :+ Given(last, s"${Changes.asked} = $sum") else givens,
      s(a, "kind") match
        case _ if unnamed => Ask.Find(List(Changes.asked))
        // "decide: find r" is no yes-or-no question
        case k if k == "find" || says.startsWith("find ") => Ask.Find(named(says, asks))
        case "prove" => Ask.Prove(any)
        case "decide" => Ask.Decide(any)
        case "max" => Ask.Max(expression(says))
        case _ => Ask.Min(expression(says))
    ))
    made.copy(unknowns = Reading.whole(made.unknowns, made.givens))

  /** the names asked for: "a, b", "find s", "s = a^3 + b^3", "s where s is their sum"; of anything else, the words */
  def named(says: String, unknowns: List[String]): List[String] =
    val text = says.trim.replaceFirst("(?i)^find\\s+", "")
      .replaceFirst("(?i)^(?:the |an )?(?:unknowns? |values? of )?", "")
    // a name at the start of `s`, and what is after it
    def name(s: String) = unknowns.sortBy(-_.length).find(n =>
      s.startsWith(n) && !(s.drop(n.length).headOption.exists(c => c.isLetterOrDigit || c == '_') &&
        n.last != ')')).map(n => n -> s.drop(n.length))
    // "s, a condition s = a + b": that "a" is the article, a word follows it
    def next(s: String): Option[(String, String)] = joined.findPrefixMatchOf(s).flatMap(m => name(m.after.toString))
      .filter((_, rest) => goesOn.findPrefixOf(rest).isDefined)
    def more(s: String): (List[String], String) =
      next(s).fold((List.empty[String], s))((n, rest) => { val (ns, end) = more(rest); (n :: ns, end) })
    name(text).map((n, rest) => { val (ns, end) = more(rest); (n :: ns, end) }) match
      case Some((ns, end)) if ends.findPrefixOf(end).isDefined && !end.trim.startsWith("==") => ns
      case _ => text.split("[, ]+").toList.filter(n => n.nonEmpty && n != "and")

  private val joined = raw"\s*(?:,\s*and\s+|,\s*|and\s+)".r
  private val goesOn = raw"\s*(?:$$|[,.;=(:]|(?:and|where|with|such|in)\b)".r
  private val ends = raw"\s*(?:$$|[=.;,(:]|[a-z]{2,}\b)".r

  private val measured =
    raw"(?i)(?:the\s+)?(expression|largest|smallest|greatest|least|maximum|minimum|value|of|max|min)\s+".r

  /** "the largest s", "the expression l*w": what is measured; "max (a, b)" is no word but a function */
  @annotation.tailrec
  def expression(says: String): String =
    val text = says.trim
    measured.findPrefixMatchOf(text) match
      case Some(m) if !(m.after.toString.startsWith("(") && Set("max", "min")(m.group(1).toLowerCase)) =>
        expression(m.after.toString)
      case _ => text

  private def unknowns(t: Task) =
    t.unknowns.map(u => s"${u.name}: ${u.meaning} (${if u.integer then "integer" else "real"})").mkString("\n")
  def show(t: Task): String =
    (t.givens.map(g => s"  ${g.says}   <- \"${g.quote}\"") :+ s"  ${Reading.ask(t.ask)}").mkString("\n")

  def say(m: Move): String = m match
    case Move.Claim(s) => s"claim $s"
    case Move.Cases(s) => s"cases $s"
    case Move.Suppose(s) => s"suppose $s"
    case Move.Conclude(s) => s"conclude $s"
    case Move.Try(s) => s"try $s"
    case Move.Drop => "drop"
    case Move.Answer(s) => s"answer $s"
  def say(v: Verdict): String = v match
    case Verdict.Proved(s) => s"PROVED: $s"
    case Verdict.NotSo(e) => s"DOES NOT FOLLOW: $e fits everything known and breaks it"
    case Verdict.Open(w) => s"NOT PROVED: $w"
    case Verdict.Unfit(w) => s"REFUSED: $w"
    case Verdict.Seen(o) => s"SEEN: $o"
    case Verdict.Opened(w) => s"OPENED: $w"

  /** what is known, where we are, what was tried: the whole of what the proposer sees */
  def viewed(v: View): String =
    val b = StringBuilder()
    b ++= s"TASK:\n${v.task.text}\n\nUNKNOWNS\n${unknowns(v.task)}\n\nASKED: ${Reading.ask(v.task.ask)}\n" +
      s"\nKNOWN (g: given, s: proved or " +
      s"supposed)\n${v.facts.map((i, f) => s"$i: $f").mkString("\n")}\n"
    if v.branches.nonEmpty then b ++= s"\nYOU ARE INSIDE: ${v.branches.mkString(" / ")}\n"
    if v.turns.nonEmpty then
      b ++= s"\nLAST STEPS\n${v.turns.takeRight(12).map(t => s"${say(t.move)}\n  ${say(t.verdict)}").mkString("\n")}\n"
    if v.found.nonEmpty then
      b ++= s"\nEXAMPLES FOUND: ${v.found.mkString("; ")}. A search found no other values of what is asked (this " +
        "proves nothing). Claim that these are all, joined by 'or'; where that is not proved, take steps towards it.\n"
    v.best.foreach { e =>
      val next = if e.contains("PROVED") then "" else
        " A search found none better (this proves nothing). Claim that nothing is better; where that is not proved, " +
          "take cases: one that can hold nothing better closes by itself."
      b ++= s"\nBEST EXAMPLE SO FAR: $e.$next\n"
    }
    b ++= s"\n${v.left} steps left. The next step:"
    b.toString
