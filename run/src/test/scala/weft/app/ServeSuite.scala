package weft.app

import _root_.mlx.llm.Models
import okay.effects.json.Json

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}

/** the OpenAI door over a real model on the GPU, called as any agent would call it */
class ServeSuite extends munit.FunSuite:
  val name = "Qwen3-0.6B-4bit"
  override def munitIgnore: Boolean = Models.snapshot("mlx-community/" + name).isEmpty
  lazy val server = { val s = Serve(name, 0); s.start(); s }
  val http = HttpClient.newHttpClient()
  override def afterAll(): Unit = if !munitIgnore then server.stop()

  def post(body: Json): HttpResponse[String] =
    http.send(HttpRequest.newBuilder(URI(s"http://127.0.0.1:${server.boundPort}/v1/chat/completions"))
      .header("Content-Type", "application/json").POST(HttpRequest.BodyPublishers.ofString(body.render)).build(),
      HttpResponse.BodyHandlers.ofString())

  def chat(question: String, extra: (String, Json)*): Json =
    Json.Obj(Vector("model" -> Json.str(name), "max_tokens" -> Json.num(40),
      "messages" -> Json.arr(Json.obj("role" -> Json.str("user"), "content" -> Json.str(question)))) ++ extra)

  test("models are listed"):
    val r = http.send(HttpRequest.newBuilder(URI(s"http://127.0.0.1:${server.boundPort}/v1/models")).build(),
      HttpResponse.BodyHandlers.ofString())
    assert(Json.fromText(r.body)("data").list.exists(_("id").string == name), r.body)

  test("a chat completion answers"):
    val r = post(chat("What is the capital of France? Answer in one word.", "max_tokens" -> Json.num(200),
      "chat_template_kwargs" -> Json.obj("enable_thinking" -> Json.Bool(false))))
    val j = Json.fromText(r.body)
    val text = j("choices").list.head("message")("content").string
    println("chat: " + text.replace("\n", "\\n"))
    assertEquals(r.statusCode, 200)
    assert(text.contains("Paris") && !text.contains("think"), text)
    assert(j("usage")("completion_tokens").int > 0)

  test("a streamed completion arrives in pieces and ends with [DONE]"):
    val r = post(chat("Say hello.", "stream" -> Json.Bool(true)))
    val events = r.body.split("\n\n").filter(_.startsWith("data: ")).map(_.stripPrefix("data: ")).toVector
    assertEquals(events.last, "[DONE]")
    val pieces = events.dropRight(1).map(e => Json.fromText(e)("choices").list.head("delta")).flatMap(_.field("content"))
      .map(_.string)
    println(s"stream: ${events.length - 1} chunks: " + pieces.mkString.replace("\n", "\\n"))
    assert(events.length > 5)
    assert(pieces.mkString.nonEmpty)

  test("tool calls in Qwen's format become OpenAI tool_calls"):
    val (content, calls) = Serve.toolCalls(
      "Sure.\n<tool_call>\n{\"name\": \"get_weather\", \"arguments\": {\"city\": \"Paris\"}}\n</tool_call>")
    assertEquals(content, "Sure.")
    assertEquals(calls.length, 1)
    assertEquals(calls.head("function")("name").string, "get_weather")
    assertEquals(Json.fromText(calls.head("function")("arguments").string)("city").string, "Paris")

  test("a temperature draws: the same seed the same text, another seed another"):
    def ask(seed: Int) =
      Json.fromText(post(chat("Tell me a short fact about the sea.", "temperature" -> Json.num(1.0),
        "seed" -> Json.num(seed), "max_tokens" -> Json.num(25), "chat_template_kwargs" ->
        Json.obj("enable_thinking" -> Json.Bool(false)))).body)("choices").list.head("message")("content").string
    val (a, b, c) = (ask(7), ask(7), ask(8))
    println(s"seed 7: $a\nseed 7: $b\nseed 8: $c")
    assertEquals(a, b)
    assertNotEquals(a, c)
