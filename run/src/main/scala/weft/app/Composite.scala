package weft.app

import okay.effects.json.Json
import java.net.{HttpURLConnection, URI}
import java.nio.charset.StandardCharsets.UTF_8

/** THE COMPOSITE MODEL (specs/composite.md): one model id, `okay/composite`, behind the APIs agents speak — OpenAI's
 * chat completions and Anthropic's messages. Each turn it decides itself: a task with an exact answer goes to the loop
 * (weft.graph.loop), anything else to the gateway behind as it came. The client configures a provider and nothing
 * else: the decision is not left to the client's prompt (opencode's default agent called the loop on 0 of 13 tasks).
 *
 *   weft composite [port]   (8095; WEFT_COMPOSITE_URL the gateway, WEFT_COMPOSITE_MODEL the model behind) */
object Composite:
  val id = "okay/composite"
  def backend: String = sys.env.getOrElse("WEFT_COMPOSITE_URL", "http://127.0.0.1:8090")
  def behind: String = sys.env.getOrElse("WEFT_COMPOSITE_MODEL", "mlx-community/Qwen4-35B-A3B-oQ4e-mtp")

  /** the two wire formats a turn comes in */
  enum Wire:
    case OpenAi, Anthropic, Responses

  // ---- the turn, as data (no network: CompositeSuite) ----

  /** a request's text parts: a string, or the text blocks of a list (`text`); Claude Code's `<system-reminder>`
   * blocks and spans are the client's, not the user's words */
  def textOf(content: Json): String =
    val raw = content match
      case Json.Str(s) => s
      case Json.Arr(parts) => parts.flatMap(p => p.field("type").map(_.string) match
        case Some("text") => p.field("text").map(_.string)
        case _ => None).mkString("\n")
      case _ => ""
    raw.replaceAll("(?s)<system-reminder>.*?</system-reminder>", "").trim

  /** whether a content holds a tool's result (Anthropic's `tool_result` blocks: the agent's own work going on) */
  private def holdsToolResult(content: Json): Boolean = content match
    case Json.Arr(parts) => parts.exists(_.field("type").exists(_.string == "tool_result"))
    case _ => false

  /** THE CANDIDATE: the user's text when the turn is the user's — the last message the user's (not a tool's result),
   * and the request an agent's main turn (it offers tools) or a plain chat (no system message). A side request (a
   * system message, no tools: a title, a summary) is never one */
  def candidate(req: Json, wire: Wire): Option[String] =
    val messages = req.field("messages").map(_.list).getOrElse(Vector.empty)
    val tools = req.field("tools").exists(_.list.nonEmpty)
    val hasSystem = wire match
      case Wire.OpenAi | Wire.Responses =>
        messages.exists(_.field("role").exists(r => r.string == "system" || r.string == "developer"))
      case Wire.Anthropic => req.field("system").exists(s => textOf(s).nonEmpty || (s match
        case Json.Arr(xs) => xs.nonEmpty
        case _ => false))
    // Claude Code puts its environment as a `system` message after the user's: the last turn is the last message
    // that is not a system one
    val isSystem = (m: Json) => m.field("role").exists(r => r.string == "system" || r.string == "developer")
    messages.filterNot(isSystem).lastOption.filter(_.field("role").exists(_.string == "user"))
      .filterNot(m => m.field("content").exists(holdsToolResult))
      .filter(_ => tools || !hasSystem)
      .map(m => m.field("content").map(textOf).getOrElse(""))
      .filter(_.nonEmpty)
      .filter(_ => !req.field("model").exists(m => m.string != id && !m.string.endsWith(id)))

  val routeSystem: String =
    "You sort a message sent to an assistant. Answer `solve` when the message is a self-contained task with an " +
      "exact answer computable from data given in the message itself: a number, a quantity with a unit, a count, a " +
      "value read off a table given in it, a program's output given its code, or a logic puzzle — people or " +
      "things, the facts about them (\"X is not the poet\", \"Y is left of Z\") and a question about who has what " +
      "— whose answer is one of the names, jobs or options it lists. Answer `pass` for anything else: work on " +
      "files, a repository or a workspace; code to write, fix, review or explain; questions about the assistant's " +
      "environment or tools; writing, summarising, explaining, opinions, a conversation; a task whose data is not " +
      "in the message."

  /** the loop's state as the assistant's message: the answer first, then why; a refusal said, never a guess */
  def answerText(state: Json): String =
    state.field("answer") match
      case Some(a) =>
        val answer = a match { case Json.Str(s) => s; case other => other.render }
        val why = state.field("because").map(_.list).getOrElse(Vector.empty).map(b => b match
          case Json.Str(s) => s
          case other => other.render).filterNot(_.matches("""h\d+"""))
        answer + (if why.isEmpty then "" else "\n\n" + why.mkString("\n"))
      case None =>
        val reason = state.field("exit").map(_.string).getOrElse(state.field("state").map(_.string).getOrElse("?"))
        s"I could not prove an answer to this, so I give none (no guess). The reason: $reason"

  /** the request for the gateway: the composite's id replaced by the model behind it */
  def forward(req: Json): Json = req match
    case Json.Obj(fs) => Json.Obj(fs.map((k, v) => if k == "model" && (v.string == id || v.string.endsWith(id)) then
      k -> Json.str(behind) else k -> v))
    case other => other

  // ---- the answers as each wire writes them ----

  private def chunk(model: String, delta: Json, finish: Option[String]): String =
    "data: " + Json.obj("id" -> Json.str(s"chatcmpl-composite-${System.nanoTime()}"),
      "object" -> Json.str("chat.completion.chunk"), "created" -> Json.num(System.currentTimeMillis() / 1000),
      "model" -> Json.str(model), "choices" -> Json.arr(Json.obj("index" -> Json.num(0), "delta" -> delta,
        "finish_reason" -> finish.fold(Json.Null)(Json.str)))).render + "\n\n"

  /** OpenAI: the whole answer (`stream`: as server-sent events, after the head already sent) */
  def openAiAnswer(model: String, text: String, stream: Boolean): String =
    if stream then
      chunk(model, Json.obj("role" -> Json.str("assistant"), "content" -> Json.str(text)), None) +
        chunk(model, Json.obj(), Some("stop")) + "data: [DONE]\n\n"
    else Json.obj("id" -> Json.str(s"chatcmpl-composite-${System.nanoTime()}"), "object" -> Json.str("chat.completion"),
      "created" -> Json.num(System.currentTimeMillis() / 1000), "model" -> Json.str(model),
      "choices" -> Json.arr(Json.obj("index" -> Json.num(0), "message" -> Json.obj("role" -> Json.str("assistant"),
        "content" -> Json.str(text)), "finish_reason" -> Json.str("stop"))),
      "usage" -> Json.obj("prompt_tokens" -> Json.num(0), "completion_tokens" -> Json.num(0),
        "total_tokens" -> Json.num(0))).render

  /** Anthropic: the whole answer as one text block (`stream`: its events) */
  def anthropicAnswer(model: String, text: String, stream: Boolean): String =
    val mid = s"msg_composite_${System.nanoTime()}"
    val usage = Json.obj("input_tokens" -> Json.num(0), "output_tokens" -> Json.num(0))
    if stream then
      def ev(name: String, j: Json) = s"event: $name\ndata: ${j.render}\n\n"
      ev("message_start", Json.obj("type" -> Json.str("message_start"), "message" -> Json.obj("id" -> Json.str(mid),
        "type" -> Json.str("message"), "role" -> Json.str("assistant"), "model" -> Json.str(model),
        "content" -> Json.arr(), "stop_reason" -> Json.Null, "stop_sequence" -> Json.Null, "usage" -> usage))) +
        ev("content_block_start", Json.obj("type" -> Json.str("content_block_start"), "index" -> Json.num(0),
          "content_block" -> Json.obj("type" -> Json.str("text"), "text" -> Json.str("")))) +
        ev("content_block_delta", Json.obj("type" -> Json.str("content_block_delta"), "index" -> Json.num(0),
          "delta" -> Json.obj("type" -> Json.str("text_delta"), "text" -> Json.str(text)))) +
        ev("content_block_stop", Json.obj("type" -> Json.str("content_block_stop"), "index" -> Json.num(0))) +
        ev("message_delta", Json.obj("type" -> Json.str("message_delta"), "delta" -> Json.obj(
          "stop_reason" -> Json.str("end_turn"), "stop_sequence" -> Json.Null), "usage" -> usage)) +
        ev("message_stop", Json.obj("type" -> Json.str("message_stop")))
    else Json.obj("id" -> Json.str(mid), "type" -> Json.str("message"), "role" -> Json.str("assistant"),
      "model" -> Json.str(model), "content" -> Json.arr(Json.obj("type" -> Json.str("text"), "text" -> Json.str(text))),
      "stop_reason" -> Json.str("end_turn"), "stop_sequence" -> Json.Null, "usage" -> usage).render

  // ---- the network ----

  /** the first question: whether doing what the message asks needs the agent's tools (a file to make, a command to
   * run, even when its content is computed): such a message is the agent's, whatever else it holds */
  val toolsSystem: String =
    "You read a message sent to an assistant that has tools (files, a shell, a repository). Answer `yes` when " +
      "doing what the message asks needs those tools: to read, create, change, save, run or show a file, a script, " +
      "a command, a test, a repository or a workspace — even when what it should produce is computed. Answer `no` " +
      "when the message can be answered from its own text alone."

  /** THE ROUTER: two questions to the model behind, each one word under the options grammar — does the message need
   * the agent's tools (yes: pass), and if not, is it a task with an exact answer (solve) or not (pass). One question
   * held both and mixed them up (a file to write with numbers in it went to the loop); an error passes */
  def route(text: String, chat: weft.graph.Chat): Boolean =
    def ask(system: String, kinds: String) =
      chat.ask(system, s"The message:\n\n$text", 4, kinds, Some("options"))._1.trim.toLowerCase
    // each question's answer away from the loop is asked once more and holds only if it comes again: on a loaded
    // gateway the same message came out either way (batched numerics). A wrong `pass` is safe, a wrong `solve` on
    // a message that needs tools is not; the tools question was `yes` on every such message of cases.tsv
    def twice(system: String, kinds: String, away: String): (String, String) =
      val a = ask(system, kinds)
      if !a.startsWith(away) then (a, "-") else (a, ask(system, kinds))
    try
      val (tools, toolsAgain) = twice(toolsSystem, "yes,no", "yes")
      val needsTools = tools.startsWith("yes") && toolsAgain.startsWith("yes")
      val (task, taskAgain) = if needsTools then ("-", "-") else twice(routeSystem, "solve,pass", "pass")
      System.err.println(s"[composite] router: tools $tools/$toolsAgain, task $task/$taskAgain")
      !needsTools && (task.startsWith("solve") || taskAgain.startsWith("solve"))
    catch case e: Exception => { System.err.println(s"[composite] router: $e — passed"); false }

  /** the loop on the user's text, waited for to the end */
  def solve(text: String, gw: String = backend): Json =
    val chat = new weft.graph.Chat(gw, behind)
    weft.graph.loop.LoopDoor.solve(text, 3L * 3600 * 1000, host = weft.graph.loop.ChatHost(chat))

  private val passHeaders = Set("content-type", "user-agent", "accept", "anthropic-version", "anthropic-beta",
    "x-api-key", "authorization", "x-okay-class", "x-okay-session")

  /** the request to the gateway as it came (the model id replaced), its response back as it comes */
  def pass(x: Http.Exchange, body: Array[Byte], gw: String = backend): Unit =
    val c = URI.create(gw + x.path).toURL.openConnection().asInstanceOf[HttpURLConnection]
    c.setRequestMethod(x.method)
    x.requestHeaders.filter((k, _) => passHeaders(k)).foreach((k, v) => c.setRequestProperty(k, v))
    c.setConnectTimeout(10000)
    c.setReadTimeout(0)
    if x.method == "POST" then
      c.setDoOutput(true)
      c.getOutputStream.write(body)
      c.getOutputStream.close()
    val status = c.getResponseCode
    val in = if status >= 400 then c.getErrorStream else c.getInputStream
    Option(c.getContentType).foreach(t => x.header("Content-Type", t))
    x.respond(status, 0)
    if in != null then
      val buf = new Array[Byte](8192)
      var n = in.read(buf)
      while n >= 0 do
        x.out.write(buf, 0, n); x.out.flush()
        n = in.read(buf)
    x.close()

  /** a long answer (the loop, or the gateway for the Responses wire): a stream's head at once and an SSE comment
   * every 10 s while it is computed (every SSE reader skips one), then the answer */
  private def beating(x: Http.Exchange, stream: Boolean)(compute: => String): Unit =
    val out = x.out
    if stream then
      x.header("Content-Type", "text/event-stream"); x.header("Cache-Control", "no-cache")
      x.respond(200, 0); out.flush()
    @volatile var done = false
    val beat = Thread(() =>
      try
        while !done do
          Thread.sleep(10000)
          if !done && stream then out.synchronized { out.write(": keep-alive\n\n".getBytes(UTF_8)); out.flush() }
      catch case _: Exception => ())
    beat.setDaemon(true); beat.start()
    val answer = try compute finally done = true
    out.synchronized {
      if !stream then { x.header("Content-Type", "application/json"); x.respond(200, answer.getBytes(UTF_8).length) }
      out.write(answer.getBytes(UTF_8)); out.flush()
    }
    x.close()

  /** the gateway's chat completion of a request (not streamed) */
  def complete(chat: Json, gw: String = backend): Json =
    val c = URI.create(gw + "/v1/chat/completions").toURL.openConnection().asInstanceOf[HttpURLConnection]
    c.setRequestMethod("POST"); c.setRequestProperty("Content-Type", "application/json")
    c.setRequestProperty("User-Agent", "okay-composite")
    c.setConnectTimeout(10000); c.setReadTimeout(0); c.setDoOutput(true)
    c.getOutputStream.write(chat.render.getBytes(UTF_8)); c.getOutputStream.close()
    val status = c.getResponseCode
    val body = String((if status >= 400 then c.getErrorStream else c.getInputStream).readAllBytes(), UTF_8)
    if status >= 400 then throw new RuntimeException(s"gateway $status: ${body.take(300)}")
    Json.fromText(body)

  /** a turn of either wire: routed, solved or passed (the Responses wire translated to chat both ways) */
  def turn(x: Http.Exchange, wire: Wire, gw: String = backend): Unit =
    // WEFT_COMPOSITE_DUMP=<dir>: each turn's request written there (what a client really sends)
    sys.env.get("WEFT_COMPOSITE_DUMP").foreach { d =>
      java.nio.file.Files.createDirectories(java.nio.file.Path.of(d))
      java.nio.file.Files.write(java.nio.file.Path.of(d, s"${System.currentTimeMillis()}-${wire}.json"), x.body)
    }
    val parsed = scala.util.Try(Json.fromText(String(x.body, UTF_8))).toOption
    val req = parsed.getOrElse(Json.obj())
    val client = x.requestHeader("user-agent").map(_.takeWhile(c => c != ' ' && c != '/')).getOrElse("?")
    val model = req.field("model").map(_.string).getOrElse(id)
    val stream = req.field("stream").exists(_.boolean)
    val chatReq = if wire == Wire.Responses then Responses.toChat(req) else req
    val task = candidate(chatReq, if wire == Wire.Responses then Wire.OpenAi else wire)
    val t0 = System.nanoTime()
    val routed = task.exists(t => route(t, new weft.graph.Chat(gw, behind)))
    task.foreach(_ => System.err.println(f"[composite] [$client] ${if routed then "solve" else "pass"} " +
      f"(routed in ${(System.nanoTime() - t0) / 1e9}%.1f s)"))
    if !routed then
      if wire != Wire.Responses then pass(x, parsed.fold(x.body)(r => forward(r).render.getBytes(UTF_8)), gw)
      else beating(x, stream) {
        val chat = try complete(forward(chatReq), gw) catch case e: Exception =>
          System.err.println(s"[composite] [$client] gateway: $e")
          Json.obj("choices" -> Json.arr(Json.obj("message" -> Json.obj("content" -> Json.str(s"(gateway: $e)")))))
        Responses.answer(model, Responses.outputOf(chat, Responses.customTools(req)), chat, stream)
      }
    else beating(x, stream) {
      val state = solve(task.get, gw)
      val text = answerText(state)
      System.err.println(f"[composite] [$client] loop ${state.field("state").map(_.string).getOrElse("?")} in " +
        f"${(System.nanoTime() - t0) / 1e9}%.0f s: ${text.linesIterator.nextOption().getOrElse("").take(80)}")
      wire match
        case Wire.OpenAi => openAiAnswer(model, text, stream)
        case Wire.Anthropic => anthropicAnswer(model, text, stream)
        case Wire.Responses => Responses.answer(model, Vector(Responses.messageItem(text)), Json.obj(), stream)
    }

  def models(x: Http.Exchange): Unit =
    val theirs = scala.util.Try {
      val c = URI.create(backend + "/v1/models").toURL.openConnection().asInstanceOf[HttpURLConnection]
      c.setConnectTimeout(5000)
      Json.fromText(String(c.getInputStream.readAllBytes(), UTF_8)).field("data").map(_.list).getOrElse(Vector.empty)
    }.getOrElse(Vector.empty)
    val ours = Json.obj("id" -> Json.str(id), "object" -> Json.str("model"), "owned_by" -> Json.str("okay-weft"))
    val b = Json.obj("object" -> Json.str("list"), "data" -> Json.Arr(ours +: theirs)).render.getBytes(UTF_8)
    x.header("Content-Type", "application/json"); x.respond(200, b.length); x.out.write(b); x.close()

  /** `weft composite check <request.json>…` (a WEFT_COMPOSITE_DUMP file, its wire in its name): the candidate's text,
   * or why it is none */
  def check(files: Seq[String]): Unit = files.foreach { f =>
    val raw = Json.fromText(java.nio.file.Files.readString(java.nio.file.Path.of(f)))
    val req = if f.contains("-Responses.") then Responses.toChat(raw) else raw
    if f.contains("-Responses.") then java.nio.file.Files.writeString(java.nio.file.Path.of(f + ".chat"), req.render)
    val wire = Wire.values.find(w => f.contains(s"-$w.")).getOrElse(Wire.OpenAi)
    val last = req.field("messages").map(_.list).getOrElse(Vector.empty).lastOption
    println(s"== $f ($wire): model ${req.field("model").map(_.render).getOrElse("-")}, " +
      s"tools ${req.field("tools").map(_.list.size).getOrElse(0)}, last ${last.flatMap(_.field("role")).map(_.render)}")
    println(candidate(req, wire).fold("not a candidate")(t => s"candidate: ${t.take(300)}"))
  }

  def main(args: Array[String]): Unit =
    if args.headOption.contains("check") then { check(args.toSeq.drop(1)); return }
    val port = args.headOption.flatMap(_.toIntOption).getOrElse(8095)
    val server = Http("127.0.0.1", port)
    server.context("/v1/models", models)
    server.context("/v1/chat/completions", x => turn(x, Wire.OpenAi))
    server.context("/v1/responses", x => turn(x, Wire.Responses))
    server.context("/v1/messages", x => if x.path.startsWith("/v1/messages/count_tokens") then pass(x, x.body)
      else turn(x, Wire.Anthropic))
    server.context("/", x => pass(x, x.body))
    server.start()
    System.err.println(s"[composite] $id on 127.0.0.1:${server.port}, the model behind $behind at $backend")
