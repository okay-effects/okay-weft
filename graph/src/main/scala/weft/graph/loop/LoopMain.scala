package weft.graph.loop

import okay.effects.json.Json
import weft.graph.{Chat, Run}
import java.nio.file.{Files, Path}

/** THE REAL HOST: every step that needs a model asks it through `ask` (system, user, max tokens) => (reply, tokens).
 * What has an exact solver needs nothing else. For a class without one the model proposes candidate answers, a second
 * ask verifies each against the slice of the model alone (a MODEL check, labelled so in its evidence), and when all are
 * refuted a third names the causes and a fourth amends the model for one cause. */
final class ChatHost(ask: (String, String, Int, List[Ty]) => (String, Int), budget: Int) extends Host:
  /** a model asked with no grammar (a test's fake, an endpoint that has none) */
  def this(ask: (String, String, Int) => (String, Int)) = this((s, u, n, _) => ask(s, u, n), 1800)
  val tokens = java.util.concurrent.atomic.AtomicInteger(0)
  /** every ask says the types its reply may be of (`shape`): a gateway that knows them decodes under their grammar
   * (specs/loop.md §3.6), so a reply that is not of one cannot be written */
  private def say(system: String, user: String, max: Int = 600, shape: List[Ty] = Nil): String =
    val (r, n) = ask(system, user, max, shape); tokens.addAndGet(n); r
  private def json(text: String): Option[Json] =
    val f = text.indexOf('{'); val t = text.lastIndexOf('}')
    if f < 0 || t < f then None else scala.util.Try(Json.fromText(text.substring(f, t + 1))).toOption

  def writeModel: Modeller.Writer = (system, prose, history) => writeTyped(system, prose, history, Nil)
  override def writeTyped: Modeller.TypedWriter = (system, prose, history, shape) =>
    // the last shape is the model's own type: of all classes, or of the few the task was found to be of
    say(system + "\nThe JSON is one of these shapes:\n" + shape.lastOption.fold(ModelJson.template)(Doc.describe),
      prose + (if history.nonEmpty then "\n" + history else ""), budget, shape)

  /** names, the empty ones left out; none at all is no answer */
  private def names(xs: List[String]): Option[Val] =
    Some(xs.map(_.trim).filter(_.nonEmpty)).filter(_.nonEmpty).map(Val.names)
  private def sol(j: Json): Option[Val] = j match
    case Json.Num(n) => Some(if n.isWhole then Val.VInt(n.toBigInt) else Val.dec(n))
    case Json.Str(t) if t.trim.isEmpty => None   // no answer is no hypothesis (loop39h loops-L2 "answered" "")
    case Json.Str(t) => okay.calc.Rational.parse(t.trim).map(r => if r.d == 1 then Val.VInt(r.n) else Val.VDec(r))
      .orElse(names(t.split(",").toList))
    case Json.Arr(xs) => names(xs.toList.collect { case Json.Str(t) => t })
    case _ => None

  def hypothesise(p: Problem): List[Hypothesis] = p match
    case t: Table => queries(t)
    case _ => free(p)

  /** a table's hypotheses are queries (TableQuery): programs over its rows, run exactly; one per reading of the question */
  /** the readings of a table computed but not taken, by table: what `again` offers first */
  private val untaken = scala.collection.mutable.Map.empty[Table, List[(String, List[String], Val)]]

  /** every hypothesis refuted: a table's queries again — first the readings computed and not taken, then new queries
   * written told why the earlier ones were refuted (the fault was the query, not the table) */
  override def again(p: Problem, refuted: List[(Hypothesis, String)]): List[Hypothesis] = p match
    case t: Table =>
      val wrong = refuted.flatMap(_._1.expects).toSet
      val why = refuted.map((h, w) => s"- ${h.claim}\n  refuted because: $w").mkString("\n")
      untaken.remove(t).getOrElse(Nil).filterNot(r => wrong(r._3)) match
        case Nil => queries(t, "\nEARLIER QUERIES WERE REFUTED; write new ones that answer what the refutation says:\n" +
          why).filterNot(_.expects.exists(wrong))
        case rest => rest.zipWithIndex.map { case ((r, py, x), i) =>
          queryHypothesis(i, r, py, x, s"\n(the reading taken first was refuted: ${refuted.map(_._2).mkString("; ")})") }
    case _ => Nil

  /** a hypothesis of a query: the check sees the question and the columns, not the rows: the number is the machine's,
   * and a check given the rows recounted them wrongly and refuted a right answer (tq5 groupby-L3-s21) */
  private def queryHypothesis(i: Int, reading: String, python: List[String], x: Val, note: String) =
    Hypothesis(s"h${i + 1}", List("ask", "columns"),
      s"the answer is $x: reading the question as \"$reading\", the query computed it exactly:\n" +
        python.mkString("\n") + note, Some(x))

  private def queries(t: Table, feedback: String = ""): List[Hypothesis] =
    val reply = say("You are given a TABLE as JSON (columns, rows) and what \"ask\" asks of it. Answer by QUERIES: Python " +
      "programs over the table, each setting `answer`. A program is given `columns` (the names in order), `rows` (a list " +
      "of tuples, one cell per column) and `records` (a list of dicts by column name); it uses no other data. Write TWO " +
      "readings of the question: first the most LITERAL one (each phrase applied exactly as worded, nothing added), then " +
      "the closest other way a reader could take it. For each reading write its query TWICE, the second written another " +
      "way (a loop where the first uses a comprehension, or the reverse): the two must compute the same. Reply with one " +
      "JSON object: {\"answers\":[{\"reading\":\"<what the question asks, in your words>\",\"python\":[\"<one line an " +
      "item, no comments>\"],\"again\":[\"<the same query written another way>\"]}, <the second reading, the same>]}.",
      ModelJson.encode(t).render + feedback, shape = List(ChatHost.queries))
    def lines(a: Json, k: String) = a.field(k).map(_.list.toList.collect { case Json.Str(s) => s }).getOrElse(Nil)
    def run(python: List[String]): Option[Val] =
      val r = TableQuery.run(t, python)
      // a query that fails is no hypothesis; why is said on the run's log, so the language can grow to what is written
      r.left.foreach(e => System.err.println(s"[query] $e\n" + python.map("    | " + _).mkString("\n")))
      r.toOption.filter(_.show.trim.nonEmpty)
    // a reading counts when its two queries, written two ways, agree: two versions of one program catch a bug in one
    // (tq6 groupby-L3-s22: max over a dict's keys took the last name, not the largest total, and the check passed it)
    val readings = json(reply).flatMap(_.field("answers")).map(_.list.toList).getOrElse(Nil).map { a =>
      val (python, again) = (lines(a, "python"), lines(a, "again"))
      // a version that fails is no evidence against the other (tq7: the second version had a missing parenthesis or a
      // name out of its scope, and four right readings were refused); two that RUN and differ are a bug in one
      val v: Option[Either[String, (List[String], Val)]] = (run(python), run(again)) match
        case (Some(x), Some(y)) if x == y => Some(Right((python, x)))
        case (Some(x), Some(y)) => Some(Left(s"its two queries disagree: ${x.show} and ${y.show}"))
        case (Some(x), None) => Some(Right((python, x)))
        case (None, Some(y)) => Some(Right((again, y)))
        case (None, None) => None
      (a.field("reading").fold("")(_.string), v) }
    val bad = readings.collect { case (r, Some(Left(why))) => s"\"$r\": $why" }
    // a reading whose queries disagree may be the question's: no answer is taken over it (a refusal, not a guess)
    if bad.nonEmpty then { System.err.println("[query] " + bad.mkString("; ")); return Nil }
    val ran = readings.collect { case (r, Some(Right((p, x)))) => (r, p, x) }
    def hypothesis(i: Int, reading: String, python: List[String], x: Val, others: String) =
      queryHypothesis(i, reading, python, x, others)
    // readings that agree are one answer; readings that differ are a choice the question's words must make
    if ran.map(_._3).distinct.size <= 1 then ran.take(1).map((r, p, x) => hypothesis(0, r, p, x, ""))
    else choose(t, ran.map((r, _, x) => (r, x))) match
      case Some(i) =>
        val others = ran.zipWithIndex.filter(_._2 != i).map((o, _) => s"\"${o._1}\" gives ${o._3}").mkString("; ")
        val (r, p, x) = ran(i)
        untaken(t) = ran.zipWithIndex.filter(_._2 != i).map(_._1)
        List(hypothesis(0, r, p, x, s"\n(other readings, not the question's words: $others)"))
      case None =>
        System.err.println("[query] the readings differ and none is the question's words: " +
          ran.map((r, _, x) => s"\"$r\" = $x").mkString("; "))
        Nil

  /** which reading the question's words state, when readings give different answers: a comparison, not a yes/no */
  private def choose(t: Table, readings: List[(String, Val)]): Option[Int] =
    // asked twice, the readings in one order and then reversed: a choice that follows the order, not the words, is
    // none (tq9 groupby-L3-s12: the misreading listed first was chosen, where tq8 chose the other)
    val n = readings.size
    (chooseOnce(t, readings), chooseOnce(t, readings.reverse).map(n - 1 - _)) match
      case (Some(a), Some(b)) if a == b => Some(a)
      case (a, b) =>
        System.err.println(s"[query] the choice of reading follows the order, not the words: ${a.map(_ + 1)} then ${
          b.map(_ + 1)}"); None

  private def chooseOnce(t: Table, readings: List[(String, Val)]): Option[Int] =
    val reply = say("A question about a table can be read in these ways, and they give different answers. Which reading " +
      "do the question's WORDS state — each phrase taken exactly as written, no word added (\"the largest total\" is the " +
      "total of everything unless the words narrow it)? If the words do not decide, say none. Reply with one JSON " +
      "object: {\"because\":\"<the phrase that decides, first>\",\"reading\":<the number of the reading, or 0 for none>}.",
      "Question: " + t.ask.what + "\nReadings:\n" + readings.zipWithIndex.map { case ((r, x), i) => s"${i + 1}. $r (gives $x)" }
        .mkString("\n"), shape = List(ChatHost.choice(readings.size)))
    json(reply).flatMap(_.field("reading")).collect { case Json.Num(n) if n.isWhole => n.toInt - 1 }
      .filter(i => i >= 0 && i < readings.size)

  private def free(p: Problem): List[Hypothesis] =
    val reply = say("You are given a MODEL of a task as JSON. Propose up to 3 candidate answers to what \"ask\" asks, " +
      "computed from the model only. Reply with one JSON object: {\"answers\":[{\"reason\":\"<the working, first>\"," +
      "\"value\":<number or text>,\"uses\":[\"<the places of the model the answer is computed from, as parts[1].value>\"]}]}.",
      ModelJson.encode(p).render, shape = List(ChatHost.answers(p)))
    val v = Problem.typed.toVal(p)
    // the places an answer uses, when it names them and they are places of the model; else the whole model
    def about(a: Json): List[String] =
      val uses = a.field("uses").map(_.list.toList.collect { case Json.Str(s) => s }).getOrElse(Nil)
        .filter(u => weft.graph.loop.Path.parse(u).flatMap(Tree.get(v, _)).isRight)
      if uses.isEmpty then List("*") else ("ask" :: uses).distinct
    json(reply).flatMap(_.field("answers")).map(_.list.toList).getOrElse(Nil).zipWithIndex.flatMap { (a, i) =>
      // a value of the type asked is read by it (Wire); free text as before
      val typed = ChatHost.valueTy(p)
      def read(j: Json): Option[Val] =
        if typed == Ty.Text then sol(j) else scala.util.Try(Wire.fromJson(typed, j, "")).toOption.orElse(sol(j))
      // a value that shows as nothing is no answer (s12b speed-L1 was "answered" with "" after a check that held)
      a.field("value").flatMap(read).filter(_.show.trim.nonEmpty).map(x =>
        Hypothesis(s"h${i + 1}", about(a), s"the answer is $x: ${a.field("reason").fold("")(_.string)}", Some(x))) }

  def check(h: Hypothesis, slice: Map[String, String]): Verdict =
    val query = if h.claim.contains("the query computed it exactly") then
      "The claim's number was computed by running its query over the table's rows (not shown: the number is exact, " +
        "any value, 0 too, can be right). Judge the CODE only: does the query compute EXACTLY what \"ask\" asks — every " +
        "condition and grouping the question states, a maximum taken over the values meant (not over the names) — and " +
        "is its reading the question's? "
    else ""
    val reply = say("Verify a claim against a MODEL of a task, given as JSON fields; use nothing else. " + query +
      "Reply with one JSON object: " +
      "{\"because\":\"<the working, first>\",\"holds\":true|false,\"witness\":\"...\"}.",
      "Claim: " + h.claim + "\nModel fields:\n" + slice.map((k, v) => s"$k: $v").mkString("\n"),
      shape = List(ChatHost.verdict))
    json(reply) match
      case Some(j) if j.field("holds").exists(_ == Json.Bool(true)) =>
        h.expects.fold(Verdict.Failed(h.id, "a claim with no value"))(v =>
          Verdict.Proved(h.id, v, List("model-check (weaker than an exact check): " + j.field("because").fold("")(_.string))))
      case Some(j) => Verdict.Refuted(h.id, j.field("witness").orElse(j.field("because")).fold("")(_.string))
      case None => Verdict.Failed(h.id, "the check did not answer in JSON")

  def diagnose(p: Problem, verdicts: List[Verdict]): Analysis =
    val reply = say("Every candidate answer for a task's MODEL was refuted. Say in two sentences what the refutations share, then " +
      "name up to 2 causes (a wrong or missing field of the model, or a reading of the prose that could differ). Reply with one JSON " +
      "object: {\"summary\":\"...\",\"causes\":[\"...\"]}.",
      "Model: " + ModelJson.encode(p).render + "\nRefutations:\n" + verdicts.map {
        case Verdict.Refuted(i, w) => s"$i: $w"; case v => v.toString }.mkString("\n"),
      shape = List(ChatHost.analysis))
    json(reply) match
      case Some(j) => Analysis.Diagnose(j.field("summary").fold("every hypothesis was refuted")(_.string),
        j.field("causes").map(_.list.toList.collect { case Json.Str(t) => t }).getOrElse(Nil))
      case None => Analysis.Exit("every hypothesis was refuted; the analysis did not answer in JSON")

  /** the amendment is a PATCH (specs/loop.md §3.4): the places that are wrong, changed; the rest of the model is kept
   * as it was, not written again. A whole model in reply is still read. */
  def amend(p: Problem, cause: String): Option[Problem] =
    val t = Problem.typed
    val reply = say("A MODEL of a task is suspected of this fault: " + cause + "\nIf the fault is real, reply with a " +
      "PATCH that changes only what is wrong, one JSON object:\n" + PatchLang.form +
      "\nIf it is not, reply {\"fault\":false}.",
      "The model:\n" + ModelJson.encode(p).render + "\n" + PatchLang.shown(t.ty, t.toVal(p)), budget,
      List(PatchLang.ty(t.ty, t.toVal(p)), ChatHost.noFault))
    json(reply) match
      case Some(j) if j.field("fault").exists(_ == Json.Bool(false)) => None
      case Some(j) if PatchLang.isPatch(j) => PatchLang.applyTo(p, PatchLang.complete(j)).toOption.filter(_ != p)
      case _ => ModelJson.decode(reply).toOption.filter(_.toString != p.toString)

object ChatHost:
  /** asks `chat`, each reply under the grammar of its types (`schema`, the types as `kind`); `LOOP_GRAMMAR=0`: none.
   * After `until` (`System.nanoTime`) it asks nothing more: a loop nobody waits for ends at its next question */
  def apply(chat: weft.graph.Chat, budget: Int = 1800, until: Option[Long] = None): ChatHost =
    new ChatHost((s, u, n, shape) =>
    if until.exists(_ - System.nanoTime() < 0) then throw new RuntimeException("out of time")
    else if shape.isEmpty || !grammars then chat.ask(s, u, n)
    else chat.ask(s, u, n, kind = TyJson.kind(shape), format = Some("schema")), budget)

  val grammars: Boolean = !sys.env.get("LOOP_GRAMMAR").contains("0")

  import Ty.*
  /** the replies' types, in the order the prompts name their fields: candidate answers (each `uses` one of the
   * model's places), a check's verdict, the analysis of refutations, an amendment that finds no fault */
  def answers(p: Problem): Ty =
    val places = Tree.nodes(Problem.typed.toVal(p)).map(_._1).filterNot(_.isRoot).map(_.show).distinct
    Record(List("answers" -> Many(Record(List("reason" -> Text, "value" -> valueTy(p),
      "uses" -> (if places.isEmpty then Many(Text) else Several(places)))))))
  /** the type of an answer: the one asked (`Typed`, a count, a choice), else text (a quantity with its unit, a list) -
   * so under a grammar a value is written in its type (loop39q genetics-L3 wrote ":dec 0.0563" as text) */
  def valueTy(p: Problem): Ty = p.ask.kind match
    case AskKind.Typed(t) if t.atomic => t
    case AskKind.Count | AskKind.Index(_) => Int
    // a quantity is answered as its number in the unit asked (s12b speed-L1: free text left the value empty)
    case AskKind.Quantity(_, _) => Dec
    case AskKind.Choice(os) if os.nonEmpty => Enum(os)
    case _ => Text
  /** a table's hypotheses: a reading of the question and the query for it, one line an item */
  /** a table's hypotheses: exactly TWO readings (a tuple: a model asked for two wrote one, tq6 s23), each its query
   * written twice, one line an item */
  private val reading: Ty = Record(List("reading" -> Text, "python" -> Many(Text), "again" -> Many(Text)))
  val queries: Ty = Record(List("answers" -> Tuple(List(reading, reading))))
  /** the choice among n readings: the phrase that decides, then its number (0: the words do not decide) */
  def choice(n: Int): Ty = Record(List("because" -> Text, "reading" -> Int))
  val verdict: Ty = Record(List("because" -> Text, "holds" -> Bool, "witness" -> Text))
  val analysis: Ty = Record(List("summary" -> Text, "causes" -> Many(Text)))
  val noFault: Ty = Record(List("fault" -> Bool))

/** the loop over a tasks file, the output in the format `Analyze` reads (the same as `agentic`) */
@main def looprun(endpoint: String, model: String, tasksFile: String, out: String, limit: String = "1000"): Unit =
  val tasks = Files.readAllLines(Path.of(tasksFile)).toArray.toList.map(_.toString).filter(_.trim.nonEmpty).take(limit.toInt).map { l =>
    val j = Json.fromText(l); (j("id").string, j("prompt").string) }
  val done = Run.done(Path.of(out))
  val w = Files.newBufferedWriter(Path.of(out), java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND)
  val runs = Path.of(out).toAbsolutePath.getParent.resolve("loop-" + Path.of(out).getFileName.toString.stripSuffix(".jsonl"))
  tasks.zipWithIndex.filterNot((t, _) => done(t._1)).foreach { case ((id, prose), n) =>
    val t0 = System.nanoTime()
    val host = ChatHost(new Chat(endpoint, model))
    val r = try Loop.run(id, prose, host, Store.disk(runs))
      catch case e: Exception => Result.Exited(s"error: ${e.getMessage}", 0)
    val (answer, ending) = r match
      case Result.Answered(v, _, _) => (v.toString, "answered")
      case Result.Exited(why, _) => ("", why.take(120))
    w.write(Json.obj("id" -> Json.str(id), "answer" -> Json.str(answer), "tokens" -> Json.num(host.tokens.get),
      "planner" -> Json.num(0), "executors" -> Json.num(host.tokens.get), "nodes" -> Json.num(1),
      "ending" -> Json.str(ending)).render + "\n"); w.flush()
    System.err.println(f"[${n + 1}/${tasks.size}] $id: $answer ($ending, ${host.tokens.get} tokens, ${(System.nanoTime() - t0) / 1e9}%.0f s)") }
  w.close()
