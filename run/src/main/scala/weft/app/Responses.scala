package weft.app

import okay.effects.json.Json

/** OPENAI'S RESPONSES WIRE (codex speaks only it) as chat completions, the wire the gateway speaks
 * (specs/composite.md §4): a request translated to a chat request, a chat answer translated back to a response.
 * The translation is data, no network (CompositeSuite) */
object Responses:

  private def textOfParts(content: Json): String = content match
    case Json.Str(s) => s
    case Json.Arr(parts) => parts.flatMap(p => p.field("text").map(_.string)).mkString("\n")
    case _ => ""

  /** a `custom` tool (codex's freeform `apply_patch`) offered as a function of one text argument, `input` */
  private val customParams = Json.obj("type" -> Json.str("object"), "properties" -> Json.obj("input" ->
    Json.obj("type" -> Json.str("string"), "description" -> Json.str("the tool's input, as its description says"))),
    "required" -> Json.arr(Json.str("input")))

  /** the names of the request's `custom` tools: their calls go back as `custom_tool_call` items */
  def customTools(req: Json): Set[String] =
    req.field("tools").map(_.list).getOrElse(Vector.empty)
      .filter(_.field("type").exists(_.string == "custom")).flatMap(_.field("name").map(_.string)).toSet

  private def tool(t: Json): Option[Json] =
    val kind = t.field("type").map(_.string).getOrElse("function")
    val name = t.field("name").map(_.string)
    (kind, name) match
      case ("function", Some(n)) =>
        Some(Json.obj("type" -> Json.str("function"), "function" -> Json.obj(Seq("name" -> Json.str(n)) ++
          t.field("description").map("description" -> _) ++
          Seq("parameters" -> t.field("parameters").getOrElse(Json.obj("type" -> Json.str("object"))))*)))
      case ("custom", Some(n)) =>
        Some(Json.obj("type" -> Json.str("function"), "function" -> Json.obj("name" -> Json.str(n),
          "description" -> Json.str(t.field("description").map(_.string).getOrElse("")), "parameters" -> customParams)))
      case _ => None // web_search, local_shell and the like: the gateway has none

  /** THE REQUEST: `instructions` a system message; `input` (a string, or items) messages; function calls an
   * assistant's tool calls, their outputs tool messages; reasoning items dropped */
  def toChat(req: Json): Json =
    val items = req.field("input") match
      case Some(Json.Str(s)) => Vector(Json.obj("type" -> Json.str("message"), "role" -> Json.str("user"),
        "content" -> Json.str(s)))
      case Some(Json.Arr(xs)) => xs
      case _ => Vector.empty
    val out = Vector.newBuilder[Json]
    req.field("instructions").map(_.string).filter(_.nonEmpty).foreach(s =>
      out += Json.obj("role" -> Json.str("system"), "content" -> Json.str(s)))
    var calls = Vector.empty[Json] // consecutive calls: one assistant message
    def flush(): Unit = if calls.nonEmpty then
      out += Json.obj("role" -> Json.str("assistant"), "content" -> Json.Null, "tool_calls" -> Json.Arr(calls))
      calls = Vector.empty
    items.foreach { it =>
      it.field("type").map(_.string).getOrElse("message") match
        case "message" =>
          flush()
          val role = it.field("role").map(_.string).getOrElse("user") match
            case "developer" => "system"
            case r => r
          out += Json.obj("role" -> Json.str(role), "content" -> Json.str(textOfParts(it("content"))))
        case "function_call" | "custom_tool_call" =>
          val args = it.field("arguments").map(_.string)
            .getOrElse(Json.obj("input" -> Json.str(it.field("input").map(_.string).getOrElse(""))).render)
          calls :+= Json.obj("id" -> Json.str(it.field("call_id").map(_.string).getOrElse("call")),
            "type" -> Json.str("function"), "function" -> Json.obj("name" -> it("name"), "arguments" -> Json.str(args)))
        case "function_call_output" | "custom_tool_call_output" =>
          flush()
          val output = it("output") match
            case Json.Str(s) => s
            case o => textOfParts(o) match { case "" => o.render; case t => t }
          out += Json.obj("role" -> Json.str("tool"), "tool_call_id" -> it("call_id"), "content" -> Json.str(output))
        case _ => () // reasoning and the like
    }
    flush()
    val tools = req.field("tools").map(_.list).getOrElse(Vector.empty).flatMap(tool)
    Json.obj((Seq("model" -> req("model"), "messages" -> Json.Arr(out.result()), "stream" -> Json.bool(false)) ++
      (if tools.nonEmpty then Seq("tools" -> Json.Arr(tools)) else Nil) ++
      req.field("tool_choice").filter(_.isInstanceOf[Json.Str]).map("tool_choice" -> _) ++
      req.field("parallel_tool_calls").map("parallel_tool_calls" -> _) ++
      req.field("temperature").map("temperature" -> _) ++
      req.field("max_output_tokens").map("max_tokens" -> _))*)

  private def nid(p: String) = s"${p}_composite_${System.nanoTime()}"

  /** THE ANSWER: a chat completion's message as the response's output items — its text a message, each tool call a
   * function call (a custom tool's a custom tool call, its `input` unwrapped) */
  def outputOf(chat: Json, custom: Set[String]): Vector[Json] =
    val m = chat.field("choices").flatMap(_.list.headOption).flatMap(_.field("message")).getOrElse(Json.obj())
    val text = m.field("content").map(textOfParts).getOrElse("")
    val message = if text.isEmpty then Vector.empty else Vector(messageItem(text))
    val calls = m.field("tool_calls").map(_.list).getOrElse(Vector.empty).map { c =>
      val f = c("function")
      val name = f("name").string
      val args = f.field("arguments").map(_.string).getOrElse("{}")
      val cid = c.field("id").map(_.string).getOrElse(nid("call"))
      if custom(name) then
        val input = scala.util.Try(Json.fromText(args)("input").string).getOrElse(args)
        Json.obj("type" -> Json.str("custom_tool_call"), "id" -> Json.str(nid("ctc")),
          "status" -> Json.str("completed"), "call_id" -> Json.str(cid), "name" -> Json.str(name), "input" -> Json.str(input))
      else Json.obj("type" -> Json.str("function_call"), "id" -> Json.str(nid("fc")), "status" -> Json.str("completed"),
        "call_id" -> Json.str(cid), "name" -> Json.str(name), "arguments" -> Json.str(args))
    }
    message ++ calls

  def messageItem(text: String): Json =
    Json.obj("type" -> Json.str("message"), "id" -> Json.str(nid("msg")), "status" -> Json.str("completed"),
      "role" -> Json.str("assistant"), "content" -> Json.arr(Json.obj("type" -> Json.str("output_text"),
        "text" -> Json.str(text), "annotations" -> Json.arr())))

  private def usageOf(chat: Json): Json =
    val u = chat.field("usage").getOrElse(Json.obj())
    def n(k: String) = u.field(k).getOrElse(Json.num(0))
    Json.obj("input_tokens" -> n("prompt_tokens"), "output_tokens" -> n("completion_tokens"),
      "total_tokens" -> n("total_tokens"))

  def response(model: String, output: Vector[Json], chat: Json = Json.obj()): Json =
    Json.obj("id" -> Json.str(nid("resp")), "object" -> Json.str("response"),
      "created_at" -> Json.num(System.currentTimeMillis() / 1000), "status" -> Json.str("completed"),
      "model" -> Json.str(model), "output" -> Json.Arr(output), "usage" -> usageOf(chat))

  /** the whole answer as the wire writes it: a response object, or (`stream`) its events */
  def answer(model: String, output: Vector[Json], chat: Json, stream: Boolean): String =
    val r = response(model, output, chat)
    if !stream then r.render
    else
      var seq = 0
      def ev(name: String, fields: (String, Json)*) =
        seq += 1
        s"event: $name\ndata: ${Json.obj((Seq("type" -> Json.str(name), "sequence_number" -> Json.num(seq)) ++
          fields)*).render}\n\n"
      val inProgress = r match
        case o: Json.Obj => Json.Obj(o.fields.map((k, v) => k match
          case "status" => k -> Json.str("in_progress")
          case "output" => k -> Json.arr()
          case _ => k -> v))
        case o => o
      val items = output.zipWithIndex.map { (it, i) =>
        val idx = "output_index" -> Json.num(i)
        val text = if it("type") == Json.str("message") then
          val t = it("content").list.head("text")
          ev("response.output_text.delta", idx, "item_id" -> it("id"), "content_index" -> Json.num(0), "delta" -> t)
        else ""
        ev("response.output_item.added", idx, "item" -> it) + text + ev("response.output_item.done", idx, "item" -> it)
      }
      ev("response.created", "response" -> inProgress) + items.mkString +
        ev("response.completed", "response" -> r)
