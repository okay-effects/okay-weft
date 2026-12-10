package weft.graph

import okay.effects.json.Json


/** A MODEL BEHIND AN OPENAI-COMPATIBLE ENDPOINT (okay-mlx, `weft serve`): a question, the reply and the tokens it cost.
 * A reasoning block (`</think>`) is cut from the reply, its tokens still counted. */
final class Chat(val endpoint: String, val model: String, val grammar: Option[String] = None,
    val tap: Option[(String, String, String) => Unit] = None):
  def ask(system: String, user: String, maxTokens: Int): (String, Int) =
    val fields = Seq("model" -> Json.str(model), "temperature" -> Json.num(0), "max_tokens" -> Json.num(maxTokens),
      "messages" -> Json.arr(Json.obj("role" -> Json.str("system"), "content" -> Json.str(system)),
        Json.obj("role" -> Json.str("user"), "content" -> Json.str(user)))) ++
      grammar.map(g => "response_format" -> Json.obj("type" -> Json.str("weft_grammar"), "name" -> Json.str(g)))
    val body = Json.obj(fields*).render
    val resp = Post.json(endpoint + "/v1/chat/completions", body)
    val j = Json.fromText(resp)
    val text = j("choices").list.headOption.map(c => c("message")("content")).collect { case Json.Str(s) => s }.getOrElse("")
    val tokens = j("usage").field("completion_tokens").map(_.int).getOrElse(0)
    val reply = text.split("</think>").last.trim
    tap.foreach(_(system, user, reply))
    (reply, tokens)

  /** the same model, every exchange handed to `f` (system, user, reply) */
  def tapped(f: (String, String, String) => Unit): Chat = new Chat(endpoint, model, grammar, Some(f))

/** THE EXECUTORS (SPEC §17.3 handler of `Exec`): a model node asks `chat` with the problem, the node's goal and the results
 * of its dependencies, and reads the answer by the node's schema; `vote` and `pick` are functions over the dependencies'
 * values; tool nodes (calc, prog) are the engine's, through `Exact` and `Write`. A level's model nodes run at once; it
 * is also the writer (`Write.Host`) of the sources a level asks for. */
final class RemoteExec(chat: Chat, problem: String) extends Exec.Host, Write.Host:
  import RemoteExec.read
  private val system = "You are an executor: one small step of a larger plan. Do exactly the step asked, using the known " +
    "results given; be brief and careful. End with a line 'Answer: <value>' and nothing after it."

  /** the sources the engine asks for (`Write`): one model call each, a level's at once */
  def ask(rs: Vector[Write.Request]): Vector[Write.Reply] =
    val out = new Array[Write.Reply](rs.length)
    val ts = rs.indices.map { i => Thread(new Runnable { def run(): Unit =
      out(i) = try
        val r = rs(i)
        val known = r.variables.map((k, v) => s"$k = $v").mkString("\n")
        val user = s"Problem:\n$problem\n\nYour step: ${r.step}\n" + (if known.nonEmpty then s"\nVariables defined:\n$known\n" else "") +
          s"\nThe value must be ${r.expect}." + r.history
        val (text, t) = chat.ask(r.system, user, r.budget)
        Write.Reply(text, t)
      catch case e: Exception => Write.Reply(s"# no source: ${e.getMessage}", 0) }) }
    ts.foreach(_.start())
    ts.foreach(_.join())
    out.toVector

  def run(jobs: Vector[Job]): Vector[Result] =
    val out = new Array[Result](jobs.length)
    val ts = jobs.indices.map { i => Thread(new Runnable { def run(): Unit =
      out(i) = try one(jobs(i)) catch case e: Exception =>
        Result(jobs(i).node.id, Status.Failed, Value.Absent, Nil, 0, s"executor error: ${e.getMessage}") }) }
    ts.foreach(_.start())
    ts.foreach(_.join())
    out.toVector

  private def one(j: Job): Result =
    val n = j.node
    n.how match
      case How.Tool(name) => Result(n.id, Status.Failed, Value.Absent, Nil, 0, s"`$name` is a tool node: it runs in the engine (Exact, Write), not in Exec")
      case How.Code("pick") =>
        val last = n.deps.lastOption.flatMap(j.inputs.get)
        last.fold(Result(n.id, Status.Failed, Value.Absent, Nil, 0, "no dependency"))(r =>
          Result(n.id, if r.status == Status.Failed then Status.Failed else Status.Proved, n.schema.coerce(r.value),
            Nil, 0, s"picked ${r.id}"))
      case How.Code(_) =>
        val vs = n.deps.flatMap(j.inputs.get).filter(_.status != Status.Failed).map(_.value)
        val chosen = vote(vs.toVector)
        Result(n.id, if chosen == Value.Absent then Status.Failed else Status.Proved, chosen, Nil, 0, s"voted among ${vs.size}")
      case How.Model(_) =>
        val known = n.deps.flatMap(j.inputs.get).map(r => s"- ${r.id} = ${show(r.value)}").mkString("\n")
        val user = s"Problem:\n$problem\n\nYour step: ${n.goal}\n" + (if known.nonEmpty then s"\nKnown results:\n$known\n" else "") +
          s"\n${ask(n.schema)}"
        val (text, tokens) = chat.ask(system, user, n.budget)
        val value = read(text, n.schema)
        val status = (n.kind, value) match
          case (Kind.Check, Value.Str(s)) if s.equalsIgnoreCase("no") => Status.Refuted
          case (_, Value.Absent) => Status.Failed
          case _ => Status.Proved
        Result(n.id, status, if value == Value.Absent then Value.Str(text.takeRight(200)) else value, Nil, tokens, text)

  private def ask(s: Schema): String = s match
    case Schema.Number(u) => s"End with 'Answer: <a number${if u.nonEmpty then s" in $u" else ""}>'."
    case Schema.Choice(os) => s"End with 'Answer: <one of ${os.mkString(", ")}>'."
    case Schema.Text => "End with 'Answer: <your answer>'."

  private def show(v: Value): String = if v == Value.Absent then "(none)" else Value.text(v)

  /** the majority among numbers equal to 3 digits (else the median), or among words */
  private def vote(vs: Vector[Value]): Value =
    val xs = vs.collect { case Value.Num(x) => x }
    if xs.nonEmpty then
      def same(a: Double, b: Double) = math.abs(a - b) <= 1e-3 * math.max(1.0, math.abs(a))
      val groups = xs.map(x => xs.filter(same(x, _))).maxBy(_.size)
      if groups.size * 2 > xs.size || groups.size > 1 then Value.Num(groups.head)
      else Value.Num(xs.sorted.apply(xs.size / 2))
    else
      val ss = vs.collect { case Value.Str(s) => s.trim.toLowerCase }
      if ss.isEmpty then Value.Absent else Value.Str(ss.groupBy(identity).maxBy(_._2.size)._1)

object Chat:
  /** a planner run by Weft (`weft/<repo>` at okay-mlx's gateway) is decoded under the plan grammar; others cannot be */
  def grammarFor(model: String): Option[String] = if model.startsWith("weft/") then Some("plan") else None

object RemoteExec:
  /** the value a reply gives by a schema; `Absent` when it gives none */
  def read(text: String, s: Schema): Value =
    val tail = text.linesIterator.toList.reverse.find(_.trim.toLowerCase.startsWith("answer:")).map(_.trim.drop(7).trim).getOrElse(text.trim)
    s match
      case Schema.Number(_) =>
        """-?\d+(?:\.\d+)?(?:[eE][-+]?\d+)?""".r.findAllIn(tail.replace(",", "")).toList.lastOption.flatMap(_.toDoubleOption).fold(Value.Absent: Value)(Value.Num(_))
      case Schema.Choice(os) => os.find(o => tail.toLowerCase.contains(o.toLowerCase)).fold(Value.Absent: Value)(Value.Str(_))
      case Schema.Text => if tail.isEmpty then Value.Absent else Value.Str(tail.stripPrefix("**").stripSuffix("**").trim)

