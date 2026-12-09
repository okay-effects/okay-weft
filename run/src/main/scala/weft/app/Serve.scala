package weft.app

import _root_.mlx.llm.Models
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import okay.effects.json.Json
import weft.models.Sampling

import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets
import java.util.concurrent.Executors

/** THE MODEL SERVER: an OpenAI-compatible HTTP door (`/v1/models`, `/v1/chat/completions`, streaming by SSE) over
 * the Weft program, so any agent that speaks that API can use a model run by Weft. One model resident; a request for
 * another loads it and frees the first. `batch`: requests run TOGETHER (SPEC §16, `BatchEngine`: the weights read once
 * for all running requests, no prefix reuse); else one at a time with the conversation's prefix reused. */
final class Serve(initial: String, port: Int, host: String = "127.0.0.1", batch: Boolean = false):
  private var engine: Generator | Null = null
  private val server = HttpServer.create(InetSocketAddress(host, port), 0)
  server.setExecutor(Executors.newCachedThreadPool())

  def boundPort: Int = server.getAddress.getPort

  private def engineFor(model: String): Generator = synchronized {
    val e = engine
    val want = if model.isEmpty then initial else model
    if e != null && (e.name == want || want == initial && e.name == initial) then e
    else
      if e != null then e.close()
      engine = null
      val (repo, adapter) = Main.withAdapter(want)
      val dir = Main.resolve(repo)
      val loaded = if batch then BatchEngine(want, dir) else Engine(want, dir, adapter)
      engine = loaded
      loaded
  }

  private def send(x: HttpExchange, status: Int, body: String, contentType: String = "application/json"): Unit =
    val bytes = body.getBytes(StandardCharsets.UTF_8)
    x.getResponseHeaders.add("Content-Type", contentType)
    x.sendResponseHeaders(status, bytes.length)
    x.getResponseBody.write(bytes)
    x.close()

  private def error(x: HttpExchange, status: Int, message: String): Unit =
    send(x, status, Json.obj("error" -> Json.obj("message" -> Json.str(message), "type" -> Json.str("weft"))).render)

  server.createContext("/v1/models", x =>
    val data = Main.runnable().map(r => Json.obj("id" -> Json.str(r.stripPrefix("mlx-community/")),
      "object" -> Json.str("model"), "owned_by" -> Json.str("weft")))
    send(x, 200, Json.obj("object" -> Json.str("list"), "data" -> Json.arr(data*)).render))

  server.createContext("/v1/chat/completions", x =>
    try
      val req = Json.fromText(String(x.getRequestBody.readAllBytes, StandardCharsets.UTF_8))
      val model = req.field("model").map(_.string).getOrElse("")
      val messages = req("messages").list
      val tools = req.field("tools").map(_.list).getOrElse(Vector.empty)
      val max = req.field("max_tokens").map(_.int).orElse(req.field("max_completion_tokens").map(_.int)).getOrElse(512)
      val stream = req.field("stream").exists(_.boolean)
      val sampling = Sampling(req.field("temperature").map(_.double.toFloat).getOrElse(0f),
        req.field("top_k").map(_.int).getOrElse(0), req.field("top_p").map(_.double.toFloat).getOrElse(1f),
        req.field("seed").map(_.int).getOrElse(scala.util.Random.nextInt(1 << 20)))
      // a request with a seed asks for a run that reproduces: the whole prompt is computed, not taken from the cache
      val reuse = req.field("seed").isEmpty
      val e = engineFor(model)
      val extra: Map[String, Any] = req.field("chat_template_kwargs").map(_.record.map {
        case (k, Json.Bool(b)) => k -> (b: Any)
        case (k, v) => k -> (scala.util.Try(v.string).getOrElse(v.render): Any) }.toMap).getOrElse(Map.empty)
      val prompt = e.chat.prompt(messages, tools, extra).toVector
      val id = "chatcmpl-" + java.lang.Long.toHexString(System.nanoTime())
      def chunk(delta: Json, finish: Json): String =
        Json.obj("id" -> Json.str(id), "object" -> Json.str("chat.completion.chunk"), "model" -> Json.str(e.name),
          "choices" -> Json.arr(Json.obj("index" -> Json.num(0), "delta" -> delta, "finish_reason" -> finish))).render
      if stream && tools.isEmpty then
        x.getResponseHeaders.add("Content-Type", "text/event-stream")
        x.getResponseHeaders.add("Cache-Control", "no-cache")
        x.sendResponseHeaders(200, 0)
        val out = x.getResponseBody
        def event(s: String): Unit = { out.write(("data: " + s + "\n\n").getBytes(StandardCharsets.UTF_8)); out.flush() }
        event(chunk(Json.obj("role" -> Json.str("assistant"), "content" -> Json.str("")), Json.Null))
        val made = Vector.newBuilder[Int]
        var shown = ""
        val tokens = e.generate(prompt, max, sampling = sampling, reuse = reuse, onToken = { t =>
          made += t
          val text = e.chat.tokenizer.decode(made.result())
          // a character cut in the middle of its bytes is sent when it is whole
          if !text.endsWith("�") && text.length > shown.length then
            event(chunk(Json.obj("content" -> Json.str(text.substring(shown.length))), Json.Null))
            shown = text })
        event(chunk(Json.obj(), Json.str(if tokens.length >= max then "length" else "stop")))
        event("[DONE]")
        x.close()
      else
        val tokens = e.generate(prompt, max, _ => (), sampling, reuse)
        val text = e.chat.tokenizer.decode(tokens)
        val (content, calls) = Serve.toolCalls(text)
        val finish = if calls.nonEmpty then "tool_calls" else if tokens.length >= max then "length" else "stop"
        val message = Json.Obj(Vector("role" -> Json.str("assistant"),
          "content" -> (if content.isEmpty && calls.nonEmpty then Json.Null else Json.str(content))) ++
          (if calls.isEmpty then Vector.empty else Vector("tool_calls" -> Json.arr(calls*))))
        if stream then
          x.getResponseHeaders.add("Content-Type", "text/event-stream")
          x.sendResponseHeaders(200, 0)
          val delta = Json.Obj(message.fields :+ ("tool_calls" -> Json.arr(calls.zipWithIndex.map((c, i) =>
            Json.Obj(("index" -> Json.num(i)) +: c.record))*)) filterNot (_._1 == "tool_calls" && calls.isEmpty))
          val body = "data: " + chunk(delta, Json.Null) + "\n\ndata: " + chunk(Json.obj(), Json.str(finish)) +
            "\n\ndata: [DONE]\n\n"
          x.getResponseBody.write(body.getBytes(StandardCharsets.UTF_8))
          x.close()
        else
          send(x, 200, Json.obj("id" -> Json.str(id), "object" -> Json.str("chat.completion"),
            "model" -> Json.str(e.name),
            "choices" -> Json.arr(Json.obj("index" -> Json.num(0), "message" -> message,
              "finish_reason" -> Json.str(finish))),
            "usage" -> Json.obj("prompt_tokens" -> Json.num(prompt.length), "completion_tokens" -> Json.num(tokens.length),
              "total_tokens" -> Json.num(prompt.length + tokens.length))).render)
    catch case ex: Exception => try error(x, 500, ex.toString) catch case _: Exception => x.close())

  def start(): Unit = server.start()
  def stop(): Unit =
    server.stop(0)
    val e = engine
    if e != null then e.close()

object Serve:
  /** the text with Qwen's `<tool_call>{json}</tool_call>` blocks taken out, and those calls as OpenAI tool calls */
  def toolCalls(text: String): (String, Vector[Json]) =
    val re = "(?s)<tool_call>\\s*(\\{.*?\\})\\s*</tool_call>".r
    val calls = re.findAllMatchIn(text).zipWithIndex.flatMap { (m, i) =>
      scala.util.Try(Json.fromText(m.group(1))).toOption.map { j =>
        val args = j.field("arguments").getOrElse(Json.obj())
        Json.obj("id" -> Json.str(s"call_$i"), "type" -> Json.str("function"),
          "function" -> Json.obj("name" -> j("name"), "arguments" -> Json.str(args.render))) }
    }.toVector
    (re.replaceAllIn(text, "").trim, calls)

  def main(args: Array[String]): Unit =
    val model = args.headOption.getOrElse(sys.error("usage: weft serve <model> [--port N] [--host H] [--batch]"))
    def flag(n: String) = args.indexOf(n) match { case -1 => None; case i => args.lift(i + 1) }
    val s = Serve(model, flag("--port").map(_.toInt).getOrElse(8080), flag("--host").getOrElse("127.0.0.1"),
      args.contains("--batch"))
    s.start()
    System.err.println(s"[weft] serving $model on http://${flag("--host").getOrElse("127.0.0.1")}:${s.boundPort}/v1")
    Thread.currentThread.join()
