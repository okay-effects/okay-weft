package weft.steps

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.{Files, Path}
import okay.effects.json.Json
import okay.proof.Certificate
import weft.graph.loop.{Ty, TyJson}

/** `sbt "steps/run <a task's text, or a file's name>"`: read, solved step by step, every step printed as it is judged.
 * WEFT_STEPS_URL (http://127.0.0.1:8090/v1), WEFT_STEPS_MODEL, WEFT_STEPS_BUDGET (40 steps) */
object Main:
  def chat(url: String, model: String, tokens: java.util.concurrent.atomic.AtomicInteger)(
      system: String,
      user: String,
      shape: Option[Ty],
      temperature: Double
  ): String = send(url, model, tokens)(
    system,
    user,
    if shape.isEmpty then 2500 else 1500,
    // decoded under the type's grammar: a reply of another form cannot be written
    shape.toList.map(t => "response_format" -> Json.obj(
      "type" -> Json.Str("weft_grammar"),
      "name" -> Json.Str("schema"),
      "kind" -> Json.Str(TyJson.kind(List(t)))
    )),
    temperature
  )

  def send(url: String, model: String, tokens: java.util.concurrent.atomic.AtomicInteger)(
      system: String,
      user: String,
      most: Int,
      more: List[(String, Json)] = Nil,
      temperature: Double = 0
  ): String =
    def msg(r: String, c: String) = Json.obj("role" -> Json.Str(r), "content" -> Json.Str(c))
    val body = Json.obj(List(
      "model" -> Json.Str(model),
      "temperature" -> Json.Num(temperature),
      "max_tokens" -> Json.Num(most),
      "messages" -> Json.Arr(Vector(msg("system", system), msg("user", user)))
    ) ++ more*)
    val r = client.send(
      HttpRequest.newBuilder(URI.create(s"$url/chat/completions")).header("content-type", "application/json")
        .header("user-agent", "weft-steps").POST(HttpRequest.BodyPublishers.ofString(body.render)).build(),
      HttpResponse.BodyHandlers.ofString()
    )
    if r.statusCode != 200 then sys.error(s"the model answers ${r.statusCode}: ${r.body.take(300)}")
    val j = Json.fromText(r.body)
    j.field("usage").flatMap(_.field("completion_tokens")).foreach {
      case Json.Num(n) => tokens.addAndGet(n.toInt); case _ => ()
    }
    j.field("choices").collect { case Json.Arr(cs) if cs.nonEmpty => cs.head }.flatMap(_.field("message"))
      .flatMap(_.field("content")).collect { case Json.Str(s) => s }.getOrElse(sys.error(
        s"no reply: ${r.body.take(300)}"
      ))
  /** the model with no form asked of its reply; only with `WEFT_STEPS_DRAFT=1`: a draft
   * first made the solver twice as slow and solved no more (specs/steps.md) */
  def thinking(url: String, model: String, tokens: java.util.concurrent.atomic.AtomicInteger)(
      system: String,
      user: String
  ): String =
    if sys.env.get("WEFT_STEPS_DRAFT").contains("1") then send(url, model, tokens)(system, user, 4000) else ""

  /** no form asked of the reply, and not much of it */
  def short(url: String, model: String, tokens: java.util.concurrent.atomic.AtomicInteger)(
      system: String,
      user: String
  ): String = send(url, model, tokens)(system, user, 1500)

  /** THE MODEL ALONE, free to reason, no form asked of it (held to a grammar it wrote no reasoning and an empty
   * answer): what is given, marked as not proved, where there is no proof */
  def alone(url: String, model: String, tokens: java.util.concurrent.atomic.AtomicInteger)(text: String): String =
    send(url, model, tokens)(
      "Solve the task. Think step by step and check your result. End with one line \"ANSWERS: \" and a JSON list of " +
        "every possible answer, each the list of the numbers asked, in the order asked: ANSWERS: [[1, 2], [3, 4]]. " +
        "No answer is possible: ANSWERS: []",
      text,
      6000
    )

  /** the line it ends with, as it wrote it */
  def answers(reply: String): Option[String] =
    raw"ANSWERS:[\s*]*(\[.*\])".r.findAllMatchIn(reply).toList.lastOption.map(_.group(1))

  /** the run came to an end that is proved */
  def proved(r: Either[String, Run]): Boolean = r.exists(_.outcome match
    case Outcome.Determined(_) | Outcome.Contradictory(_, _) => true
    case _ => false)

  private lazy val client = HttpClient.newHttpClient()

  /** the answer in a reply of the model alone; None where it says that none is possible */
  def freely(reply: String): Option[String] =
    Some(answers(reply).getOrElse("no answer it could state")).filter(_.filterNot(_.isWhitespace) != "[]")

  /** `alone`: the reply of the model solving freely, asked for only where the conditions contradict each other */
  def solve(task: Task, model: Model, budget: Int, out: String => Unit, alone: => String): Either[String, Run] =
    Steps.of(task).map(_.solve(
      model.propose(model.draft(task)),
      budget,
      t =>
        out(s"  ${Model.say(t.move)}    (${t.why})\n      ${Model.say(t.verdict)}"),
      plain = true,
      freely = () => freely(alone)
    ))

  def told(r: Run): String = r.outcome match
    case Outcome.Determined(Answer.Values(a, es, rests, p)) =>
      val again = Certificate.checkAlone(Certificate.of(p)).fold(
        w => s"THE CERTIFICATE DOES NOT CHECK: $w",
        _ => "the proof checked again from its text"
      )
      val near =
        if es.exists(_.contains("≈")) then " (≈: there is such a number, by a change of sign; not the kernel's proof)"
        else ""
      s"SOLVED: $a\n  nothing else is possible: proved from\n" +
        s"${rests.map("    " + _).mkString("\n")}\n  possible: ${es.mkString("; ")}$near\n  $again"
    case Outcome.Determined(Answer.Yes(_)) => "PROVED"
    case Outcome.Determined(Answer.No(e)) => s"NO: $e fits every condition"
    case Outcome.Contradictory(rests, _) =>
      s"THE CONDITIONS CONTRADICT EACH OTHER:\n${rests.map("    " + _).mkString("\n")}"
    case Outcome.Open(Doubt.Read(c, other), end) =>
      s"NOT SETTLED: the text may or may not say \"$c\", and the answer hangs on it. " +
        other.fold("")(e => s"Read otherwise, this is possible: $e. ") + "Read as it was:\n" +
        told(Run(end, r.turns))
    case Outcome.Open(Doubt.Freely(other), end) =>
      s"NOT SETTLED: as the text was read, no answer is possible; solved freely, the model finds $other. " +
        s"One of these conditions may be read wrongly:\n${told(Run(end, r.turns))}"
    case Outcome.Unknown(known) => s"NOT SOLVED. Known so far:\n${known.map("    " + _).mkString("\n")}"

  def main(args: Array[String]): Unit =
    val given_ = args.mkString(" ")
    val text = if given_.length < 200 && Files.isRegularFile(Path.of(given_)) then
      Files.readString(Path.of(given_)).trim
    else given_
    if text.isEmpty then { System.err.println("a task's text, or a file with it, is wanted"); sys.exit(2) }
    val tokens = java.util.concurrent.atomic.AtomicInteger(0)
    val t0 = System.nanoTime()
    val url = sys.env.getOrElse("WEFT_STEPS_URL", "http://127.0.0.1:8090/v1")
    val name = sys.env.getOrElse("WEFT_STEPS_MODEL", "mlx-community/Qwen4-35B-A3B-oQ4e-mtp")
    val model = Model(
      chat(url, name, tokens),
      println,
      thinking(url, name, tokens)
    )
    val budget = sys.env.get("WEFT_STEPS_BUDGET").flatMap(_.toIntOption).getOrElse(40)
    lazy val free = alone(url, name, tokens)(text)
    val r = model.read(text).flatMap(solve(_, model, budget, println, free))
    println(r.fold(why => s"NOT READ: $why", told))
    if !proved(r) then
      println(
        s"\nNOT PROVED, the model's own answer (it may be wrong): ${answers(free).getOrElse(free.takeRight(600))}"
      )
    println(
      f"${(System.nanoTime() - t0) / 1e9}%.0f s, ${tokens.get} tokens written, ${r.fold(_ => 0, _.turns.length)} steps"
    )
