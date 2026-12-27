package weft.steps

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.{Files, Path}
import okay.effects.json.Json
import weft.graph.loop.{Ty, TyJson}

/** `sbt "stepsJVM/run <a task's text, or a file's name>"`: read, solved step by step, every step printed as it is judged.
 * WEFT_STEPS_URL (http://127.0.0.1:8090/v1), WEFT_STEPS_MODEL, WEFT_STEPS_BUDGET (8 steps) */
object Main:
  import Solver.*

  def chat(url: String, model: String, tokens: java.util.concurrent.atomic.AtomicInteger)(
      system: String,
      user: String,
      shape: Ty,
      temperature: Double
  ): String = send(url, model, tokens)(
    system,
    user,
    1500,
    // decoded under the type's grammar: a reply of another form cannot be written
    List("response_format" -> Json.obj(
      "type" -> Json.Str("weft_grammar"),
      "name" -> Json.Str("schema"),
      "kind" -> Json.Str(TyJson.kind(List(shape)))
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

  def alone(url: String, model: String, tokens: java.util.concurrent.atomic.AtomicInteger)(text: String): String =
    send(url, model, tokens)(
      Solver.aloneWords,
      text,
      6000
    )

  private lazy val client = HttpClient.newHttpClient()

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
    val budget = sys.env.get("WEFT_STEPS_BUDGET").flatMap(_.toIntOption).getOrElse(8)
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
