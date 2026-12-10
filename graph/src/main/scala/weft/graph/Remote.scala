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
 * of its dependencies, and reads the answer by the node's schema; a `calc` node is computed; `vote` and `pick` are
 * functions over the dependencies' values. A level's model nodes run at once. */
final class RemoteExec(chat: Chat, problem: String, exact: Exact.Registry = Exact.standard) extends Exec.Host, Write.Host:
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

  private def nums(j: Job): Map[String, Double] =
    j.inputs.collect {
      case (id, Result(_, _, Value.Num(x), _, _, _)) => id.value -> x
      // a number a model wrote as text ("Answer: 8" on a text node): the calc needs it as one
      case (id, Result(_, _, Value.Str(s), _, _, _)) if s.trim.replace(",", "").toDoubleOption.isDefined =>
        id.value -> s.trim.replace(",", "").toDouble
    }

  private def one(j: Job): Result =
    val n = j.node
    n.how match
      case How.Tool(name) => tool(j, name)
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

  /** A TOOL NODE (SPEC §17.8): the node names a subsystem of `exact`; its source is the goal (Direct) or written by a
   * model from the goal (Written, the refusal told back, twice at most); the machine answers exactly */
  private def tool(j: Job, name: String): Result =
    val n = j.node
    val inputs: Map[String, Datum] = j.inputs.collect { case (id, r) if r.status != Status.Failed => id.value -> datumOf(r.value) }
    exact(name) match
      case None => Result(n.id, Status.Failed, Value.Absent, Nil, 0, s"no subsystem `$name`")
      case Some(sys) => sys.language.writing match
        case Writing.Direct =>
          val numeric = inputs.filter(_._2.isInstanceOf[Datum.Str]) ++ nums(j).map((k, v) => k -> Datum.Num(v))
          sys.run(Request(name, n.goal, numeric, Budget())) match
            case Right(a) => Result(n.id, Status.Proved, valueOf(a.value, n.schema), Nil, 0, s"${n.goal} = ${Datum.show(a.value)}")
            case Left(r) => Result(n.id, Status.Failed, Value.Absent, Nil, 0, r.message)
        case Writing.Written(writer) =>
          val known = inputs.map((k, v) => s"$k = ${Datum.show(v)}").mkString("\n")
          val first = s"Problem:\n$problem\n\nYour step: ${n.goal}\n" + (if known.nonEmpty then s"\nVariables defined:\n$known\n" else "") +
            s"\nThe value must be ${n.schema match { case Schema.Number(_) => "a number"; case Schema.Choice(os) => "one of " + os.mkString(", "); case Schema.Text => "a short text" }}."
          var tokens = 0
          val log = StringBuilder()
          def attempt(prompt: String, left: Int): Result =
            val (text, t) = chat.ask(writer, prompt, math.max(n.budget, 1500))
            tokens += t
            val code = codeOf(text)
            log ++= s"--- source\n$code\n"
            sys.run(Request(name, code, inputs, Budget())) match
              case Right(a) =>
                val value = valueOf(a.value, n.schema)
                log ++= s"--- value ${Datum.show(a.value)} (${a.steps} steps, ${a.millis} ms, ${a.device})\n"
                if value == Value.Absent && left > 0 then
                  attempt(prompt + s"\n\nYour source gave ${Datum.show(a.value)}, which is not ${n.schema}. Fix it.", left - 1)
                else Result(n.id, if value == Value.Absent then Status.Failed else Status.Proved, value, Nil, tokens, log.toString)
              case Left(r) =>
                log ++= s"--- refused ${r.message}\n"
                if left > 0 then attempt(prompt + s"\n\nYour source:\n$code\nwas refused: ${r.message}. Write a corrected one.", left - 1)
                else Result(n.id, Status.Failed, Value.Absent, Nil, tokens, log.toString)
          attempt(first, 2)

  private def datumOf(v: Value): Datum = v match
    case Value.Num(x) => if x == x.toLong && math.abs(x) < 1e15 then Datum.Int(BigInt(x.toLong)) else Datum.Num(x)
    case Value.Str(t) => Datum.Str(t)
    case Value.Absent => Datum.Nothing

  /** the program in a model's reply: the first fenced block, else the whole text */
  private def codeOf(text: String): String =
    val i = text.indexOf("```")
    if i < 0 then text.trim
    else
      val rest = text.substring(i + 3)
      val body = rest.dropWhile(_ != '\n').drop(1)
      val end = body.indexOf("```")
      (if end < 0 then body else body.substring(0, end)).trim

  private def valueOf(d: Datum, s: Schema): Value = (d, s) match
    case (Datum.Str(t), Schema.Number(_)) => read(t, s)
    case (x, Schema.Number(_)) => Datum.number(x).fold(read(Datum.show(x), s))(Value.Num(_))
    case (x, _) => read("Answer: " + Datum.show(x), s)

  private def ask(s: Schema): String = s match
    case Schema.Number(u) => s"End with 'Answer: <a number${if u.nonEmpty then s" in $u" else ""}>'."
    case Schema.Choice(os) => s"End with 'Answer: <one of ${os.mkString(", ")}>'."
    case Schema.Text => "End with 'Answer: <your answer>'."

  private def show(v: Value): String = v match
    case Value.Num(x) => if x == x.toLong && math.abs(x) < 1e15 then x.toLong.toString else x.toString
    case Value.Str(s) => s
    case Value.Absent => "(none)"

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

