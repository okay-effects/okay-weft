package weft.graph

import okay.effects.json.Json

import java.nio.file.{Files, Path}

/** ROUTES THAT CHECK EACH OTHER (SPEC §17.12): the monolith is strong where a problem is read and a formula chosen, an exact
 * machine is strong where the work is counting and iterating; neither is strong everywhere, and their mistakes differ. A
 * task is run by two ROUTES at once — a chain of thought over the whole problem (a model node) and a program the model
 * writes for the whole problem and a machine runs (a `prog` node) — and the engine compares what they give. Where they
 * agree the answer stands (cheap: no third opinion); where they differ a THIRD route (the orchestrator's plan, the
 * decomposition) decides by majority, and the chain of thought breaks a three-way tie. A route that failed is no vote.
 * The orchestrator is no longer the single point of failure (a bad plan loses one vote, not the task), and an exact
 * machine can overrule a mistaken chain of thought only when another route agrees with it. */
object Hybrid:
  /** the two first routes as ONE plan: both nodes in one level, so they run at once */
  def routes(): Plan = Plan(Vector(
    Node(Id("cot"), Kind.Derive, "Solve the whole problem: reason step by step as far as you need, then answer.",
      Nil, Schema.Text, 3000, How.Model("executor")),
    Node(Id("prog"), Kind.Derive, "Compute the answer to the WHOLE problem exactly: write a program for it.",
      Nil, Schema.Text, 1500, How.Tool("prog")),
    Node(Id("ans"), Kind.Answer, "", List(Id("cot")), Schema.Text, 0, How.Code("pick"))))

  /** what a value is, for comparing two routes: one number is a number (6 significant digits), else the words */
  def canon(v: Value): String = v match
    case Value.Num(x) => num(x)
    case Value.Str(s) =>
      val ns = """-?\d+(?:\.\d+)?(?:[eE][-+]?\d+)?""".r.findAllIn(s.replace(",", "")).toList
      if ns.size == 1 then ns.head.toDoubleOption.fold(s.trim.toLowerCase)(num)
      else s.trim.toLowerCase.replaceAll("""\s+""", " ").stripSuffix(".")
    case Value.Absent => ""

  private def num(x: Double): String =
    if x.isNaN || x.isInfinite then x.toString
    else BigDecimal(x).round(new java.math.MathContext(6)).bigDecimal.stripTrailingZeros.toPlainString

  /** the text the checker reads: a number as a number, words as they are */
  def text(v: Value): String = v match
    case Value.Num(x) => if x == x.toLong && math.abs(x) < 1e15 then x.toLong.toString else x.toString
    case Value.Str(s) => s
    case Value.Absent => ""

  final case class Decision(answer: String, how: String)

  /** the vote of the routes in order of trust (a failed route, Absent, has none): the answer a majority holds, else the
   * first route's */
  def decide(votes: List[(String, Value)]): Decision =
    val live = votes.filter(v => canon(v._2).nonEmpty)
    if live.isEmpty then Decision("", "none")
    else
      val groups = live.groupBy(v => canon(v._2))
      val best = groups.values.maxBy(_.size)
      if best.size > 1 then Decision(text(best.head._2), best.map(_._1).mkString("+"))
      else Decision(text(live.head._2), live.head._1 + " (no majority)")

@main def routed(plannerEndpoint: String, plannerModel: String, execEndpoint: String, execModel: String,
    tasksFile: String, out: String, limit: String = "1000"): Unit =
  val planner = new Chat(plannerEndpoint, plannerModel, Chat.grammarFor(plannerModel)); val exec = new Chat(execEndpoint, execModel)
  val tasks = Files.readAllLines(Path.of(tasksFile)).toArray.toList.map(_.toString).filter(_.trim.nonEmpty).take(limit.toInt).map { l =>
    val j = Json.fromText(l); (j("id").string, j("prompt").string) }
  val outPath = Path.of(out)
  val done = if Files.exists(outPath) then Files.readAllLines(outPath).toArray.toList.map(_.toString).filter(_.trim.nonEmpty)
    .map(l => Json.fromText(l)("id").string).toSet else Set.empty[String]
  val w = Files.newBufferedWriter(outPath, java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND)
  val sft = sys.env.get("ORCH_SFT").map(f => Files.newBufferedWriter(Path.of(f),
    java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND))
  var answered = 0
  for ((id, problem), n) <- tasks.zipWithIndex if !done(id) do
    val t0 = System.nanoTime()
    val seen = scala.collection.mutable.ArrayBuffer.empty[Json]
    def tap(role: String)(s: String, u: String, r: String): Unit = seen.synchronized {
      seen += Json.obj("role" -> Json.str(role), "system" -> Json.str(s), "user" -> Json.str(u), "reply" -> Json.str(r)) }
    val (plannerT, execT) = if sft.isDefined then (planner.tapped(tap("planner")), exec.tapped(tap("executor"))) else (planner, exec)
    val limits = Limits(tokens = 100000, minLevels = 1)
    val (first, _) = Run.execute(Hybrid.routes(), new RemoteExec(execT, problem), limits)
    def value(o: Outcome, id: String): Value = o.results.get(Id(id)).filter(_.status != Status.Failed).map(_.value).getOrElse(Value.Absent)
    val cot = value(first, "cot"); val prog = value(first, "prog")
    var tokens = first.results.values.map(_.tokens).sum
    var planTokens = 0
    var routesUsed = List("cot" -> cot, "prog" -> prog)
    val agree = Hybrid.canon(cot).nonEmpty && Hybrid.canon(cot) == Hybrid.canon(prog)
    if !agree then
      // a third opinion: the orchestrator's decomposition
      val planned = try Planning.plan(plannerT, problem) catch case e: Exception => (Left(e.getMessage), 0)
      planTokens = planned._2
      planned._1 match
        case Right(plan) =>
          val (o, _) = Run.execute(plan, new RemoteExec(execT, problem), Planning.limits)
          tokens += o.spent
          routesUsed :+= ("plan" -> o.answer.map(_.value).getOrElse(Value.Absent))
        case Left(_) => ()
    val d = Hybrid.decide(routesUsed)
    if d.answer.nonEmpty then answered += 1
    seen.synchronized { sft.foreach { sw => sw.write(Json.obj("id" -> Json.str(id), "exchanges" -> Json.Arr(seen.toVector)).render + "\n"); sw.flush() } }
    w.write(Json.obj("id" -> Json.str(id), "answer" -> Json.str(d.answer), "tokens" -> Json.num(tokens + planTokens),
      "planner" -> Json.num(planTokens), "executors" -> Json.num(tokens), "nodes" -> Json.num(routesUsed.size),
      "ending" -> Json.str(d.how)).render + "\n"); w.flush()
    System.err.println(f"[${n + 1}/${tasks.size}] $id: ${d.answer} (${d.how}, ${tokens + planTokens} tokens, ${(System.nanoTime() - t0) / 1e9}%.0f s)")
  w.close(); sft.foreach(_.close())
  System.err.println(s"done: $answered answered")
