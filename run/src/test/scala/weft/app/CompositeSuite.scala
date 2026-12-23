package weft.app

import okay.effects.json.Json
import java.nio.charset.StandardCharsets.UTF_8

/** THE COMPOSITE MODEL'S TURN (specs/composite.md §3), as data: which requests are candidates, the user's text, the
 * loop's state as a message, the request for the gateway; and a request passed through a fake gateway whole */
class CompositeSuite extends munit.FunSuite:
  import Composite.{Wire, candidate}
  private def msg(role: String, content: String) = Json.obj("role" -> Json.str(role), "content" -> Json.str(content))
  private val tool = Json.obj("type" -> Json.str("function"), "function" -> Json.obj("name" -> Json.str("bash")))
  private def req(messages: Json*)(tools: Boolean = true, model: String = Composite.id) =
    Json.obj((Seq("model" -> Json.str(model), "messages" -> Json.arr(messages*)) ++
      (if tools then Seq("tools" -> Json.arr(tool)) else Nil))*)

  test("an agent's turn is a candidate; a tool's result, a side request and another model are not"):
    val task = "What is 23^360 mod 7?"
    assertEquals(candidate(req(msg("system", "You are opencode."), msg("user", task))(), Wire.OpenAi), Some(task))
    assertEquals(candidate(req(msg("user", task))(tools = false), Wire.OpenAi), Some(task), "a plain chat")
    assertEquals(candidate(req(msg("system", "Generate a title."), msg("user", task))(tools = false), Wire.OpenAi),
      None, "a title request: a system message, no tools")
    assertEquals(candidate(req(msg("user", task), msg("assistant", "x"), msg("tool", "y"))(), Wire.OpenAi), None)
    assertEquals(candidate(req(msg("user", task))(model = "mlx-community/Qwen4"), Wire.OpenAi), None)
    assertEquals(candidate(req(msg("user", task))(model = "okay-composite/okay/composite"), Wire.OpenAi), Some(task))

  test("Anthropic: the user's words without Claude Code's reminders; a tool_result is the agent's work"):
    val blocks = Json.arr(Json.obj("type" -> Json.str("text"), "text" -> Json.str("<system-reminder>ctx</system-reminder>")),
      Json.obj("type" -> Json.str("text"), "text" -> Json.str("How many ways to pick 3 of 7?")))
    val r = Json.obj("model" -> Json.str(Composite.id), "system" -> Json.arr(Json.obj("type" -> Json.str("text"),
      "text" -> Json.str("You are Claude Code."))), "tools" -> Json.arr(tool),
      "messages" -> Json.arr(Json.obj("role" -> Json.str("user"), "content" -> blocks)))
    assertEquals(candidate(r, Wire.Anthropic), Some("How many ways to pick 3 of 7?"))
    val env = Json.obj("role" -> Json.str("system"), "content" -> Json.str("# Environment"))
    val withEnv = Json.obj("model" -> Json.str(Composite.id), "tools" -> Json.arr(tool), "messages" -> Json.arr(
      Json.obj("role" -> Json.str("user"), "content" -> blocks), env))
    assertEquals(candidate(withEnv, Wire.Anthropic), Some("How many ways to pick 3 of 7?"),
      "Claude Code's environment, a system message after the user's")
    val result = Json.obj("model" -> Json.str(Composite.id), "tools" -> Json.arr(tool), "messages" -> Json.arr(
      Json.obj("role" -> Json.str("user"), "content" -> Json.arr(Json.obj("type" -> Json.str("tool_result"),
        "tool_use_id" -> Json.str("t1"), "content" -> Json.str("ok"))))))
    assertEquals(candidate(result, Wire.Anthropic), None)

  test("the loop's state as a message: the answer first, then why; a refusal said, no guess"):
    val answered = Json.fromText("""{"state":"answered","answer":"-21.0368144","because":["h1","NPV = -21.04"]}""")
    assertEquals(Composite.answerText(answered), "-21.0368144\n\nNPV = -21.04")
    val refused = Composite.answerText(Json.fromText("""{"state":"exited","exit":"no hypothesis survived"}"""))
    assert(refused.contains("could not prove") && refused.contains("no hypothesis survived"), refused)

  test("the request for the gateway: the composite's id replaced by the model behind, the rest as it came"):
    val f = Composite.forward(req(msg("user", "hi"))())
    assertEquals(f.field("model").map(_.string), Some(Composite.behind))
    assertEquals(f.field("messages"), req(msg("user", "hi"))().field("messages"))

  test("both wires' answers parse; a stream ends with its terminator"):
    assertEquals(Json.fromText(Composite.openAiAnswer("m", "42", false))("choices").list.head("message")("content")
      .string, "42")
    assert(Composite.openAiAnswer("m", "42", true).endsWith("data: [DONE]\n\n"))
    assertEquals(Json.fromText(Composite.anthropicAnswer("m", "42", false))("content").list.head("text").string, "42")
    assert(Composite.anthropicAnswer("m", "42", true).contains("event: message_stop"))

  test("a request that is not a task goes to the gateway whole, its answer back as it came"):
    val got = new java.util.concurrent.atomic.AtomicReference[String]("")
    val gateway = Http("127.0.0.1", 0)
    gateway.context("/v1/chat/completions", x => {
      got.set(String(x.body, UTF_8) + " ua=" + x.requestHeader("user-agent").getOrElse(""))
      val b = """{"choices":[{"message":{"content":"title"}}]}""".getBytes(UTF_8)
      x.header("Content-Type", "application/json"); x.respond(200, b.length); x.out.write(b); x.close()
    })
    gateway.start()
    val front = Http("127.0.0.1", 0)
    front.context("/v1/chat/completions", x => Composite.turn(x, Wire.OpenAi, s"http://127.0.0.1:${gateway.port}"))
    front.start()
    try
      val body = req(msg("system", "Generate a title."), msg("user", "What is 2+2?"))(tools = false).render
      val c = java.net.URI.create(s"http://127.0.0.1:${front.port}/v1/chat/completions").toURL.openConnection()
        .asInstanceOf[java.net.HttpURLConnection]
      c.setRequestMethod("POST"); c.setDoOutput(true); c.setRequestProperty("User-Agent", "opencode/2.3")
      c.setRequestProperty("Content-Type", "application/json")
      c.getOutputStream.write(body.getBytes(UTF_8)); c.getOutputStream.close()
      assertEquals(String(c.getInputStream.readAllBytes(), UTF_8), """{"choices":[{"message":{"content":"title"}}]}""")
      assert(got.get.contains(s""""model":"${Composite.behind}"""") && got.get.contains("ua=opencode/2.3"), got.get)
    finally { front.stop(); gateway.stop() }

/** OPENAI'S RESPONSES WIRE (codex) as chat completions both ways */
class ResponsesSuite extends munit.FunSuite:
  private val req = Json.fromText("""{"model":"okay/composite","instructions":"You are codex.","stream":true,
    "input":[{"type":"message","role":"developer","content":[{"type":"input_text","text":"rules"}]},
      {"type":"message","role":"user","content":[{"type":"input_text","text":"run ls"}]},
      {"type":"reasoning","summary":[]},
      {"type":"function_call","call_id":"c1","name":"shell","arguments":"{\"command\":[\"ls\"]}"},
      {"type":"function_call_output","call_id":"c1","output":"a.txt"},
      {"type":"message","role":"user","content":[{"type":"input_text","text":"What is 23^360 mod 7?"}]}],
    "tools":[{"type":"function","name":"shell","parameters":{"type":"object"}},
      {"type":"custom","name":"apply_patch","description":"patch","format":{"type":"grammar"}},
      {"type":"web_search"}]}""")

  test("a request as chat: instructions, developer as system, calls and outputs, the last user's text"):
    val chat = Responses.toChat(req)
    val roles = chat("messages").list.map(_("role").string)
    assertEquals(roles, Vector("system", "system", "user", "assistant", "tool", "user"))
    assertEquals(chat("messages").list(3)("tool_calls").list.head("function")("name").string, "shell")
    assertEquals(chat("messages").list(4)("tool_call_id").string, "c1")
    assertEquals(chat("tools").list.map(_("function")("name").string), Vector("shell", "apply_patch"))
    assertEquals(Composite.candidate(chat, Composite.Wire.OpenAi), Some("What is 23^360 mod 7?"))

  test("a chat answer as output items: text a message, a call a function call, a custom tool's its input"):
    val chat = Json.fromText("""{"choices":[{"message":{"role":"assistant","content":"ok","tool_calls":[
      {"id":"c2","type":"function","function":{"name":"shell","arguments":"{}"}},
      {"id":"c3","type":"function","function":{"name":"apply_patch","arguments":"{\"input\":\"*** Begin Patch\"}"}}]}}],
      "usage":{"prompt_tokens":5,"completion_tokens":2,"total_tokens":7}}""")
    val out = Responses.outputOf(chat, Responses.customTools(req))
    assertEquals(out.map(_("type").string), Vector("message", "function_call", "custom_tool_call"))
    assertEquals(out(2)("input").string, "*** Begin Patch")
    val events = Responses.answer("m", out, chat, stream = true)
    assert(events.startsWith("event: response.created"), events.take(80))
    val done = events.split("\n\n").last.linesIterator.toVector.last.stripPrefix("data: ")
    assertEquals(Json.fromText(done)("response")("usage")("total_tokens").int, 7)
    assertEquals(Json.fromText(Responses.answer("m", out, chat, false))("output").list.size, 3)
