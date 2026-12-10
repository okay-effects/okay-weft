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
final class RemoteExec(chat: Chat, problem: String) extends Exec.Host:
  private val system = "You are an executor: one small step of a larger plan. Do exactly the step asked, using the known " +
    "results given; be brief and careful. End with a line 'Answer: <value>' and nothing after it."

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
      case How.Tool("prog") => program(j)
      case How.Tool(_) =>
        Calc.eval(n.goal, nums(j)) match
          case Right(x) => Result(n.id, Status.Proved, Value.Num(x), Nil, 0, s"${n.goal} = $x")
          case Left(e) => Result(n.id, Status.Failed, Value.Absent, Nil, 0, e)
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

  private val coder = "You write Python programs that compute exactly what is asked; a program is run by a machine, so do not compute by hand. " +
    "Use only the standard library (math, itertools, fractions). The known values are variables already defined. " +
    "Put the final result in a variable named answer. Reply with the program in one code block and nothing else."

  /** the PROGRAM SUBAGENT (SPEC §17.8): the model writes a program for the step, the machine runs it exactly; an error is
   * told to the model, twice at most */
  private def program(j: Job): Result =
    val n = j.node
    val inputs = j.inputs.collect { case (id, r) if r.status != Status.Failed => id.value -> (r.value match
      case Value.Num(x) => if x == x.toLong && math.abs(x) < 1e15 then Prog.I(BigInt(x.toLong)) else Prog.F(x)
      case Value.Str(s) => Prog.S(s)
      case Value.Absent => Prog.NoneV) }
    val known = inputs.map((k, v) => s"$k = ${Prog.show(v)}").mkString("\n")
    val first = s"Problem:\n$problem\n\nYour step: ${n.goal}\n" + (if known.nonEmpty then s"\nVariables defined:\n$known\n" else "") +
      s"\nThe value must be ${n.schema match { case Schema.Number(_) => "a number"; case Schema.Choice(os) => "one of " + os.mkString(", "); case Schema.Text => "a short text" }}."
    var tokens = 0
    var log = StringBuilder()
    def attempt(prompt: String, left: Int): Result =
      val (text, t) = chat.ask(coder, prompt, math.max(n.budget, 1500))
      tokens += t
      val code = codeOf(text)
      log ++= s"--- program\n$code\n"
      Prog.run(code, inputs) match
        case Right(done) =>
          val value = valueOf(done.value, n.schema)
          log ++= s"--- value ${Prog.show(done.value)}\n"
          if value == Value.Absent && left > 0 then attempt(prompt + s"\n\nYour program gave ${Prog.show(done.value)}, which is not ${n.schema}. Fix it.", left - 1)
          else Result(n.id, if value == Value.Absent then Status.Failed else Status.Proved, value, Nil, tokens, log.toString)
        case Left(why) =>
          log ++= s"--- error $why\n"
          if left > 0 then attempt(prompt + s"\n\nYour program:\n$code\nfailed: $why. Write a corrected program.", left - 1)
          else Result(n.id, Status.Failed, Value.Absent, Nil, tokens, log.toString)
    attempt(first, 2)

  /** the program in a model's reply: the first fenced block, else the whole text */
  private def codeOf(text: String): String =
    val i = text.indexOf("```")
    if i < 0 then text.trim
    else
      val rest = text.substring(i + 3)
      val body = rest.dropWhile(_ != '\n').drop(1)
      val end = body.indexOf("```")
      (if end < 0 then body else body.substring(0, end)).trim

  private def valueOf(v: Prog.V, s: Schema): Value = (v, s) match
    case (Prog.I(i), _) => Value.Num(i.toDouble)
    case (Prog.F(f), _) => Value.Num(f)
    case (Prog.B(b), _) => Value.Num(if b then 1 else 0)
    case (Prog.Q(a, d), _) => Value.Num(a.toDouble / d.toDouble)
    case (Prog.S(t), Schema.Number(_)) => read(t, s)
    case (x, Schema.Number(_)) => read(Prog.show(x), s)
    case (x, _) => read("Answer: " + Prog.show(x), s)

  private def ask(s: Schema): String = s match
    case Schema.Number(u) => s"End with 'Answer: <a number${if u.nonEmpty then s" in $u" else ""}>'."
    case Schema.Choice(os) => s"End with 'Answer: <one of ${os.mkString(", ")}>'."
    case Schema.Text => "End with 'Answer: <your answer>'."

  private def show(v: Value): String = v match
    case Value.Num(x) => if x == x.toLong && math.abs(x) < 1e15 then x.toLong.toString else x.toString
    case Value.Str(s) => s
    case Value.Absent => "(none)"

  /** the value a reply gives by a schema; `Absent` when it gives none */
  def read(text: String, s: Schema): Value =
    val tail = text.linesIterator.toList.reverse.find(_.trim.toLowerCase.startsWith("answer:")).map(_.trim.drop(7).trim).getOrElse(text.trim)
    s match
      case Schema.Number(_) =>
        """-?\d+(?:\.\d+)?(?:[eE][-+]?\d+)?""".r.findAllIn(tail.replace(",", "")).toList.lastOption.flatMap(_.toDoubleOption).fold(Value.Absent: Value)(Value.Num(_))
      case Schema.Choice(os) => os.find(o => tail.toLowerCase.contains(o.toLowerCase)).fold(Value.Absent: Value)(Value.Str(_))
      case Schema.Text => if tail.isEmpty then Value.Absent else Value.Str(tail.stripPrefix("**").stripSuffix("**").trim)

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
