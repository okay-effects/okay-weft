package weft.graph

import okay.effects.json.Json


/** A MODEL BEHIND AN OPENAI-COMPATIBLE ENDPOINT (okay-mlx, `weft serve`): a question, the reply and the tokens it cost.
 * A reasoning block (`</think>`) is cut from the reply, its tokens still counted. Not final: a test asks a fake one. */
class Chat(val endpoint: String, val model: String, val grammar: Option[String] = None,
    val tap: Option[(String, String, String) => Unit] = None, val temperature: Double = 0):
  def ask(system: String, user: String, maxTokens: Int, kind: String = "",
      format: Option[String] = None): (String, Int) =
    val body = request(system, user, maxTokens, kind, format)
    val resp = Fork.guarded(endpoint)((url, limit) => Post.json(url + "/v1/chat/completions", body, limit))
    val j = Json.fromText(resp)
    val text = j("choices").list.headOption.map(c => c("message")("content")).collect { case Json.Str(s) => s }.getOrElse("")
    val tokens = j("usage").field("completion_tokens").map(_.int).getOrElse(0)
    val reply = text.split("</think>").last.trim
    tap.foreach(_(system, user, reply))
    (reply, tokens)

  /** `n` ANSWERS TO ONE PROMPT IN ONE REQUEST (OpenAI's `n`): the gateway starts them together, so a batching backend
   * steps them side by side and the model's weights are read once for all of them, where n requests at once are n
   * sequences each asking for its own. The request's tokens are given to the first answer. A gateway that ignores `n`
   * answers once: the rest are asked singly. `ORCH_SAMPLES=0`: n requests, as before */
  def askMany(system: String, user: String, maxTokens: Int, n: Int, kind: String = "",
      format: Option[String] = None): Vector[(String, Int)] =
    if n <= 1 || !Chat.samples then Vector.fill(math.max(n, 1))(()).map(_ => ask(system, user, maxTokens, kind, format))
    else
      val body = request(system, user, maxTokens, kind, format, n)
      val resp = Fork.guarded(endpoint)((url, limit) => Post.json(url + "/v1/chat/completions", body, limit))
      val j = Json.fromText(resp)
      val texts = j("choices").list.map(c => c("message")("content")).collect { case Json.Str(s) => s.split("</think>").last.trim }
      val tokens = j("usage").field("completion_tokens").map(_.int).getOrElse(0)
      texts.foreach(r => tap.foreach(_(system, user, r)))
      val got = texts.take(n).zipWithIndex.map((r, i) => (r, if i == 0 then tokens else 0))
      got ++ Vector.fill(n - got.length)(()).map(_ => ask(system, user, maxTokens, kind, format))

  /** the body of a request: the model, the sampling, the messages, and the grammar when one is asked - by name, with
   * `kind` (the plan's answer kind, the options' symbols); `n` answers when more than one is asked */
  def request(system: String, user: String, maxTokens: Int, kind: String = "",
      format: Option[String] = None, n: Int = 1): String =
    val fields = Seq("model" -> Json.str(model), "temperature" -> Json.num(temperature), "max_tokens" -> Json.num(maxTokens),
      "messages" -> Json.arr(Json.obj("role" -> Json.str("system"), "content" -> Json.str(system)),
        Json.obj("role" -> Json.str("user"), "content" -> Json.str(user)))) ++
      format.orElse(grammar).map(g => "response_format" -> Json.obj("type" -> Json.str("weft_grammar"),
        "name" -> Json.str(g), "kind" -> Json.str(kind))) ++
      (if n > 1 then Seq("n" -> Json.num(n)) else Seq.empty) ++
      Chat.penalties.map((k, v) => k -> Json.num(v))
    Json.obj(fields*).render

  /** the same model, every exchange handed to `f` (system, user, reply) */
  def tapped(f: (String, String, String) => Unit): Chat = new Chat(endpoint, model, grammar, Some(f), temperature)

  /** the same model drawing at `t` (programs written again differ: the draws are voted) */
  def at(t: Double): Chat = new Chat(endpoint, model, grammar, tap, t)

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
    // requests that are the same ask (a level of programs for one step) go as ONE request for n answers
    val groups = rs.indices.groupBy(i => rs(i)).values.toVector.map(_.sorted)
    val ts = groups.map { is => Thread(new Runnable { def run(): Unit =
      try
        val r = rs(is.head)
        val known = r.variables.map((k, v) => s"$k = $v").mkString("\n")
        // a program computes the value in full: a rounding the problem allows ("2 significant digits are enough") is
        // taken away from what the writer reads, or the 4B prints 16.0 for 15.517
        val user = s"Problem:\n${RemoteExec.unallowed(problem)}\n\nYour step (a hint, possibly wrong, from whoever steers: if it names a formula, check it against the problem, and write the program the problem calls for): ${r.step}\n" + (if known.nonEmpty then s"\nVariables defined:\n$known\n" else "") +
          s"\nWrite the program; its `answer` must be ${r.expect}." + RemoteExec.structureHint(problem) + r.history
        val answers = chat.askMany(r.system, user, r.budget, is.length, format = Option(r.lang).filter(_.nonEmpty))
        is.zip(answers).foreach { case (i, (text, t)) => out(i) = Write.Reply(text, t) }
      catch case e: Exception => is.foreach(i => out(i) = Write.Reply(s"# no source: ${e.getMessage}", 0)) }) }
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
      case How.Code("route") =>
        val reader = n.deps.headOption.flatMap(j.inputs.get)
        val symbol = reader.map(_.value).collect { case Value.Str(s) => s.trim }.getOrElse("")
        RemoteExec.routed(n.id, symbol, n.deps.drop(1).flatMap(j.inputs.get).toVector, n.schema)
      case How.Code(_) =>
        val vs = n.deps.flatMap(j.inputs.get).filter(_.status != Status.Failed).map(_.value)
        val chosen = vote(vs.toVector)
        Result(n.id, if chosen == Value.Absent then Status.Failed else Status.Proved, chosen, Nil, 0, s"voted among ${vs.size}")
      case How.Model(_) =>
        // every result of the run so far, not only the dependencies: a neighbour's value is context a narrow node lost
        val seen = if j.known.nonEmpty then j.known else n.deps.flatMap(j.inputs.get)
        val known = seen.map { r =>
          if r.status == Status.Failed then s"- ${r.id}: failed"
          else s"- ${r.id} = ${show(r.value)}" }.mkString("\n")
        val user = s"Problem:\n$problem\n\nYour step: ${n.goal}\n" + (if known.nonEmpty then s"\nKnown results:\n$known\n" else "") +
          s"\n${ask(n.schema)}"
        // a finite answer is a symbol of the formal side: the gateway decodes only the schema's options
        val (format, kind) = n.schema match
          case Schema.Choice(os) if os.nonEmpty && os.forall(o => o.nonEmpty && !o.contains(",")) =>
            (Some("options"), os.mkString(","))
          case _ => (None, "")
        val (text, tokens) = chat.ask(system, user, n.budget, kind, format)
        val value = read(text, n.schema)
        val status = (n.kind, value) match
          case (Kind.Check, Value.Str(s)) if s.equalsIgnoreCase("no") => Status.Refuted
          case (_, Value.Absent) => Status.Failed
          case _ => Status.Proved
        Result(n.id, status, if value == Value.Absent then Value.Str(text.takeRight(200)) else value, Nil, tokens, text)

  private def ask(s: Schema): String = s match
    case Schema.Number(u) => s"End with 'Answer: <a number${if u.nonEmpty then s" in $u" else ""}>'."
    case Schema.Choice(os) => s"Reply with exactly one of: ${os.mkString(", ")} - nothing else, no 'Answer:' line."
    case Schema.Text => "End with 'Answer: <your answer>'."

  private def show(v: Value): String = if v == Value.Absent then "(none)" else Value.text(v)

  /** the majority among numbers equal to 3 digits (else the median), or among words */
  private def vote(vs: Vector[Value]): Value =
    val rs = vs.collect { case r: Value.Rat => r }
    val xs = vs.collect { case Value.Num(x) => x }
    // exact values vote by equality: the most common one, the earliest among equals
    if rs.nonEmpty && xs.isEmpty then rs.groupBy(identity).values.maxBy(_.size).head
    else if xs.nonEmpty then
      def same(a: Double, b: Double) = math.abs(a - b) <= 1e-3 * math.max(1.0, math.abs(a))
      val groups = xs.map(x => xs.filter(same(x, _))).maxBy(_.size)
      if groups.size * 2 > xs.size || groups.size > 1 then Value.Num(groups.head)
      else Value.Num(xs.sorted.apply(xs.size / 2))
    else
      val ss = vs.collect { case Value.Str(s) => s.trim.toLowerCase }
      if ss.isEmpty then Value.Absent else Value.Str(ss.groupBy(identity).maxBy(_._2.size)._1)

/** THE ORCHESTRATOR'S SECOND WORD (the `Planner` handler): after a level, the plan as it should go on, from the results
 * so far. The reply is the WHOLE plan: a node it leaves out stays, a node it writes again replaces it, the new ones go
 * after them - and a reply that is not a plan changes nothing. Tokens are counted apart from the executors'. */
final class RemotePlanner(chat: Chat, problem: String) extends Planner.Host:
  private val used = new java.util.concurrent.atomic.AtomicInteger(0)
  /** the tokens the extensions cost */
  def spent: Int = used.get

  def extend(plan: Plan, results: Map[Id, Result]): Plan =
    try
      val (text, tokens) = chat.ask(RemotePlanner.system, RemotePlanner.prompt(problem, plan, results), 6000)
      used.addAndGet(tokens)
      RemotePlanner.read(text, plan)
    catch case e: Exception =>
      // an extension is an improvement, not the run: a failed call leaves the plan as it is
      System.err.println(s"extending planner error: ${e.getMessage}")
      plan

object RemotePlanner:
  val system: String =
    s"""You are the ORCHESTRATOR, and the plan you wrote is running. After each level you see the results so far and say
      |whether the plan should change. Reply with the WHOLE plan as JSON and nothing else, in the same format:
      |{"nodes":[{"id":"n1","kind":"derive","how":"model","deps":[],"schema":"number","goal":"..."}, ...]}
      |kind: derive, check, merge, answer (exactly one); how: model, calc, vote, pick, prog.
      |Keep every node that already ran, with its id and its goal, EXCEPT a failed one: leave it out, add a node with a
      |new id for another route (a different method, or an exact tool), and give its dependents the new id in deps. Add
      |nodes for what the results show is still missing, or change the deps of a node that has not run yet. If the plan
      |is fine, reply with it unchanged.
      |Rules: ids unique; deps only earlier ids; no cycles; at most ${Planning.maxNodes} nodes in all; the answer node is
      |how=calc, vote or pick, and it must rest on a check or a vote node (a chain of model steps into the answer is refused).""".stripMargin

  /** what the planner reads: the problem, the plan as JSON, and each result as a short line */
  def prompt(problem: String, plan: Plan, results: Map[Id, Result]): String =
    val order = plan.nodes.map(_.id)
    val rs = results.toVector.sortBy((id, _) => order.indexOf(id)).map { (id, r) =>
      val value = if r.value == Value.Absent then "" else s" = ${Value.text(r.value)}"
      val why = r.trace.linesIterator.nextOption().map(t => s"  (${t.take(160)})").getOrElse("")
      s"- $id: ${r.status}$value$why"
    }.mkString("\n")
    s"Problem:\n$problem\n\nThe plan so far:\n${Render.plan(plan).render}\n\nResults so far:\n$rs"

  /** the reply as the next plan: the nodes the reply leaves out stay, one it writes again replaces it, the new ones go
   * after them (promoted or demoted as a new plan's are); a reply that is not a plan is the plan unchanged */
  def read(text: String, plan: Plan): Plan =
    PlanJson.parse(text) match
      case Left(_) => plan
      case Right(next) =>
        val old = plan.byId; val nb = next.byId
        val kept = plan.nodes.map(n => nb.getOrElse(n.id, n))
        val added = Planning.promote(Planning.demote(Plan(next.nodes.filterNot(n => old.contains(n.id)))))
        val merged = Plan(kept ++ added.nodes)
        if merged.nodes.size > Planning.maxNodes then plan else merged   // over the cap: no extension

object Chat:
  /** `ORCH_SAMPLES=0` turns `n` in one request off (n requests at once, as before) */
  def samples: Boolean = sys.env.get("ORCH_SAMPLES").forall(_ != "0")

  /** THE SAMPLING PENALTIES sent with every request, OpenAI's fields: `ORCH_PRESENCE_PENALTY` (a token's logit less this
   * once it has been made) and `ORCH_FREQUENCY_PENALTY` (less this for each time). Unset: not sent, the gateway's own
   * (its models.json) holds. A greedy 4B repeats itself into a token limit (`out of tokens`): the penalties are for that */
  def penalties: Seq[(String, Double)] =
    Seq("presence_penalty" -> "ORCH_PRESENCE_PENALTY", "frequency_penalty" -> "ORCH_FREQUENCY_PENALTY")
      .flatMap((field, env) => sys.env.get(env).flatMap(_.toDoubleOption).map(field -> _))

  /** THE PLAN GRAMMAR IS ASKED OF EVERY PLANNER (SPEC §17.6): an endpoint that knows it (Weft) decodes under it, the
   * others ignore the field - so a model need not be named `weft/...` to get it */
  def grammarFor(model: String): Option[String] = Some("plan")

  /** the same model served by Weft (`weft/<model>`), when the endpoint lists it: the plan grammar decodes there; the
   * model as it is otherwise (or when the endpoint does not answer) */
  def weftName(model: String, served: Set[String]): String =
    if model.startsWith("weft/") || !served.contains("weft/" + model) then model else "weft/" + model

  /** A PLANNER: the model under the plan grammar. `ORCH_PLANNER_WEFT=1` moves it to Weft's copy (`weft/<model>`) when
   * the endpoint lists one - for a gateway that does not apply the grammar itself */
  def planner(endpoint: String, model: String): Chat =
    val served =
      if sys.env.get("ORCH_PLANNER_WEFT").forall(_ == "0") then Set.empty[String]
      else try Json.fromText(Post.get(endpoint + "/v1/models"))("data").list.map(_("id").string).toSet
      catch case _: Exception => Set.empty[String]
    val m = weftName(model, served)
    if m != model then System.err.println(s"[planner] $model is served by Weft as $m: the plan grammar decodes it")
    new Chat(endpoint, m, grammarFor(m))

  /** ONE GATEWAY, ONE BIG MODEL: a second role on the first's endpoint takes the first's model (the stronger role's),
   * so the gateway does not reload between them; the grammar is not carried to the second role. */
  def oneModel(first: Chat, endpoint: String, model: String): Chat =
    def norm(u: String) = u.stripSuffix("/").replace("localhost", "127.0.0.1")
    if norm(endpoint) == norm(first.endpoint) && model != first.model then
      System.err.println(s"[chat] $model shares ${first.endpoint} with ${first.model}: it runs as ${first.model}")
      new Chat(first.endpoint, first.model)
    else new Chat(endpoint, model)

object RemoteExec:
  /** the problem without the rounding it allows */
  /** a problem whose answer is a reagent that runs out: the program's shape is told (a writer without room to think wrote
   * one formula with one reagent's moles: 80.4 for 21.4) */
  def structureHint(problem: String): String =
    if problem.matches("(?is).*(limiting|runs? out|until one reagent).*") then
      "\n\nStructure of the program: first the moles of each reagent (mass / molar mass), then the extent of the reaction = " +
        "min over the reagents of moles / coefficient, then the product's moles = extent * its coefficient, then its mass. " +
        "Do not write the answer as one formula."
    else ""

  def unallowed(problem: String): String =
    problem.replaceAll("(?i),?\\s*(\\w+) (significant digits|decimal places) (is|are) enough", "")

  /** a route's result: the candidate `symbol` names, as the route's schema wants it; a failure says what was there */
  def routed(id: Id, symbol: String, candidates: Vector[Result], schema: Schema): Result =
    candidates.find(_.id.value == symbol).fold(Result(id, Status.Failed, Value.Absent, Nil, 0,
      s"no route `$symbol` among ${candidates.map(_.id).mkString(", ")}"))(r =>
      Result(id, if r.status == Status.Failed then Status.Failed else Status.Proved, schema.coerce(r.value), Nil, 0,
        s"routed to ${r.id}"))

  /** the value a reply gives by a schema; `Absent` when it gives none */
  def read(text: String, s: Schema): Value =
    val tail = text.linesIterator.toList.reverse.find(_.trim.toLowerCase.startsWith("answer:")).map(_.trim.drop(7).trim).getOrElse(text.trim)
    s match
      case Schema.Number(_) =>
        """-?\d+(?:\.\d+)?(?:[eE][-+]?\d+)?""".r.findAllIn(tail.replace(",", "")).toList.lastOption.flatMap(_.toDoubleOption).fold(Value.Absent: Value)(Value.Num(_))
      case Schema.Choice(os) => os.find(o => tail.toLowerCase.contains(o.toLowerCase)).fold(Value.Absent: Value)(Value.Str(_))
      case Schema.Text => if tail.isEmpty then Value.Absent else Value.Str(tail.stripPrefix("**").stripSuffix("**").trim)

