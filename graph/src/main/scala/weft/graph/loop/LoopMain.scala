package weft.graph.loop

import okay.effects.json.Json
import weft.graph.{Chat, Run}
import java.nio.file.{Files, Path}

/** THE REAL HOST: every step that needs a model asks it through `ask` (system, user, max tokens) => (reply, tokens).
 * What has an exact solver needs nothing else. For a class without one the model proposes candidate answers, a second
 * ask verifies each against the slice of the model alone (a MODEL check, labelled so in its evidence), and when all are
 * refuted a third names the causes and a fourth amends the model for one cause. */
final class ChatHost(ask: (String, String, Int) => (String, Int), budget: Int = 1800) extends Host:
  val tokens = java.util.concurrent.atomic.AtomicInteger(0)
  private def say(system: String, user: String, max: Int = 600): String =
    val (r, n) = ask(system, user, max); tokens.addAndGet(n); r
  private def json(text: String): Option[Json] =
    val f = text.indexOf('{'); val t = text.lastIndexOf('}')
    if f < 0 || t < f then None else scala.util.Try(Json.fromText(text.substring(f, t + 1))).toOption

  def writeModel: Modeller.Writer = (system, prose, history) =>
    say(system + "\nThe JSON is one of these shapes:\n" + ModelJson.template,
      prose + (if history.nonEmpty then "\n" + history else ""), budget)

  private def sol(j: Json): Option[Val] = j match
    case Json.Num(n) => Some(if n.isWhole then Val.VInt(n.toBigInt) else Val.dec(n))
    case Json.Str(t) => okay.calc.Rational.parse(t.trim).map(r => if r.d == 1 then Val.VInt(r.n) else Val.VDec(r))
      .orElse(Some(Val.names(t.split(",").toList.map(_.trim))))
    case Json.Arr(xs) => Some(Val.names(xs.toList.collect { case Json.Str(t) => t }))
    case _ => None

  def hypothesise(p: Problem): List[Hypothesis] =
    val reply = say("You are given a MODEL of a task as JSON. Propose up to 3 candidate answers to what \"ask\" asks, " +
      "computed from the model only. Reply with one JSON object: {\"answers\":[{\"value\":<number or text>," +
      "\"reason\":\"...\",\"uses\":[\"<the places of the model the answer is computed from, as parts[1].value>\"]}]}.",
      ModelJson.encode(p).render)
    val v = Problem.typed.toVal(p)
    // the places an answer uses, when it names them and they are places of the model; else the whole model
    def about(a: Json): List[String] =
      val uses = a.field("uses").map(_.list.toList.collect { case Json.Str(s) => s }).getOrElse(Nil)
        .filter(u => weft.graph.loop.Path.parse(u).flatMap(Tree.get(v, _)).isRight)
      if uses.isEmpty then List("*") else ("ask" :: uses).distinct
    json(reply).flatMap(_.field("answers")).map(_.list.toList).getOrElse(Nil).zipWithIndex.flatMap { (a, i) =>
      a.field("value").flatMap(sol).map(x =>
        Hypothesis(s"h${i + 1}", about(a), s"the answer is $x: ${a.field("reason").fold("")(_.string)}", Some(x))) }

  def check(h: Hypothesis, slice: Map[String, String]): Verdict =
    val reply = say("Verify a claim against a MODEL of a task, given as JSON fields; use nothing else. Reply with one JSON object: " +
      "{\"holds\":true|false,\"because\":\"...\",\"witness\":\"...\"}.",
      "Claim: " + h.claim + "\nModel fields:\n" + slice.map((k, v) => s"$k: $v").mkString("\n"))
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
        case Verdict.Refuted(i, w) => s"$i: $w"; case v => v.toString }.mkString("\n"))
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
      "The model:\n" + ModelJson.encode(p).render + "\n" + PatchLang.shown(t.ty, t.toVal(p)), budget)
    json(reply) match
      case Some(j) if j.field("fault").exists(_ == Json.Bool(false)) => None
      case Some(j) if PatchLang.isPatch(j) => PatchLang.applyTo(p, PatchLang.complete(j)).toOption.filter(_ != p)
      case _ => ModelJson.decode(reply).toOption.filter(_.toString != p.toString)

object ChatHost:
  def apply(chat: weft.graph.Chat): ChatHost = new ChatHost((s, u, n) => chat.ask(s, u, n))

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
