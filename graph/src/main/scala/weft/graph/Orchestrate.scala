package weft.graph

import okay.effects.json.Json
import okay.scala3.*

import java.nio.file.{Files, Path}

/** THE CEILING RUN (SPEC §17.8, stage 3): for each task a strong model PLANS (the orchestrator, JSON), small models and exact
 * tools EXECUTE it, the engine runs the plan level by level. The answers go in the format of okay-orchestra's checker.
 *   sbt "graph/runMain weft.graph.orchestrate <planner endpoint> <planner model> <executor endpoint> <executor model>
 *        <tasks.jsonl> <answers.jsonl> [limit]"
 * Tokens are counted apart: the planner's, the executors'. */
object Planning:
  val system: String =
    """You are the ORCHESTRATOR. You do not solve the task yourself: you write a PLAN as JSON that small executor models and
      |exact tools carry out. Reply with the JSON object only.
      |
      |{"nodes":[{"id":"n1","kind":"derive","how":"model","deps":[],"schema":"number","goal":"..."}, ...]}
      |
      |kind: derive (a step), check (verify a claim; schema choice:yes,no), merge, answer (the final node: exactly one).
      |how: "model" (a small model does the goal; it sees the original problem and the results of the deps),
      |@@TOOLS@@
      |     "vote" (the deps compute the same quantity in different ways; the majority or the median is taken),
      |     "pick" (the value of the last dep).
      |schema: number | text | choice:a,b,c.
      |A "calc" node's goal is ONLY an arithmetic expression over numbers and $ids (e.g. "$a * $b / 2"), never words:
      |a step that needs words is a "model" node.
      |Write the JSON compact (no spaces, no line breaks), the keys of a node in this order: id, kind, how, deps, schema, goal.
      |Rules: ids unique; deps only earlier ids; no cycles; at least two levels; at most 8 nodes; the answer node is how=calc,
      |vote or pick, never model, and its schema is what the problem asks for (a number, or a word/name as text).
      |A "prog" node computes by itself everything it is told: put ALL the numbers and the final question in its goal, so that its value is the
      |answer's value (a unit conversion or rounding asked for is part of the goal); do not split one computation between prog and calc.
      |Use "model" nodes only to READ the problem (extract a quantity, choose a formula); use "calc" for ALL arithmetic once the numbers are known; for a hard quantity give two or three
      |independent routes (different methods) and "vote". Each model node is small and self-contained: one fact or one step.
      |
      |Example, problem "A shop sells at 40 with unit cost 25 and fixed costs 30000; units to break even?":
      |{"nodes":[{"id":"price","kind":"derive","how":"model","deps":[],"schema":"number","goal":"the selling price per unit"},
      |{"id":"cost","kind":"derive","how":"model","deps":[],"schema":"number","goal":"the variable cost per unit"},
      |{"id":"fixed","kind":"derive","how":"model","deps":[],"schema":"number","goal":"the fixed costs"},
      |{"id":"units","kind":"derive","how":"calc","deps":["price","cost","fixed"],"schema":"number","goal":"$fixed/($price-$cost)"},
      |{"id":"ans","kind":"answer","how":"pick","deps":["units"],"schema":"number","goal":""}]}
      |
      |Example, problem "A program: x = 64; repeat 22 times: if x is even then x = x / 2 else x = x * 5 + 1; then print x":
      |{"nodes":[{"id":"run","kind":"derive","how":"prog","deps":[],"schema":"number","goal":"start x = 64; 22 times: if x is even x = x//2 else x = x*5+1; the final x"},
      |{"id":"ans","kind":"answer","how":"pick","deps":["run"],"schema":"number","goal":""}]}""".stripMargin.replace("@@TOOLS@@", Exact.standard.systems.map(l => "     \"" + l.name + "\" (" + l.use + "),").mkString("\n"))

  val limits: Limits = Limits(tokens = 40000, rounds = 8, minLevels = 2, retries = 1)

  /** a calc node whose goal is words, not an expression, is a step for a model (not a reason to refuse the plan); the answer
   * node stays what it was */
  def demote(p: Plan): Plan = p.copy(nodes = p.nodes.map { n =>
    if n.how == How.Tool("calc") && n.kind != Kind.Answer &&
      Exact.standard.check("calc", n.goal, n.deps.map(_.value).toSet).isLeft then n.copy(how = How.Model("executor")) else n })

  /** the other way: a model node whose goal is an expression the exact subsystems accept is exact work, not a model's,
   * made a calc node (the planner is told to do this; when it does not, this does). A derive node only - a check's
   * "no" is the model's judgement */
  def promote(p: Plan): Plan = p.copy(nodes = p.nodes.map { n =>
    val modelOrProg = n.how.isInstanceOf[How.Model] || n.how == How.Tool("prog")
    if modelOrProg && n.kind == Kind.Derive &&
      Exact.standard.check("calc", n.goal, n.deps.map(_.value).toSet).isRight then n.copy(how = How.Tool("calc")) else n })

  /** the answer the task wants, in words for the planner (`kind`: num, ints, str; empty: not said) */
  def kindWords(kind: String): String = kind match
    case "num" => "a number - end with 'Answer: <number>'"
    case "ints" => "a list of integers - end with 'Answer: <the integers>'"
    case "str" => "a word or a short text - end with 'Answer: <it>'"
    case _ => ""

  /** the answer node's schema against the task's answer kind: a word cannot come from a number node, a fixed set of
   * choices cannot give a number (a text node may still hold one: the checker reads the last number) */
  def answerKind(p: Plan, kind: String): List[Violation] =
    val want = kindWords(kind)
    p.nodes.find(_.kind == Kind.Answer).toList.flatMap { n =>
      val fits = kind match
        case "num" | "ints" => !n.schema.isInstanceOf[Schema.Choice]
        case "str" => !n.schema.isInstanceOf[Schema.Number]
        case _ => true
      if want.isEmpty || fits then Nil else List(Violation.AnswerKind(want, n.schema.toString))
    }

  /** the plan a model writes for a problem; one more try with what was wrong, then the reason it failed */
  def plan(chat: Chat, problem: String, kind: String = ""): (Either[String, Plan], Int) =
    def once(user: String): (Either[String, Plan], Int) =
      val (text, tokens) = chat.ask(system, user, 6000)
      val r = PlanJson.parse(text).map(p => promote(demote(p))).flatMap { p =>
        val v = p.check(limits) ++ answerKind(p, kind)
        if v.isEmpty then Right(p) else Left("the plan breaks the rules: " + v.mkString("; "))
      }
      (r, tokens)
    val said = kindWords(kind)
    val task = s"Problem:\n$problem" + (if said.isEmpty then "" else s"\n\nThe answer is $said.")
    val (r1, t1) = once(task)
    r1 match
      case Right(_) => (r1, t1)
      case Left(why) =>
        val (r2, t2) = once(s"$task\n\nYour previous plan was refused: $why. Write a corrected plan.")
        (r2, t1 + t2)

object Run:
  type App[X] = (Exec + Write + Exact + Store + Planner)[X]
  type WESP[X] = (Write + Exact + Store + Planner)[X]
  type ESP[X] = (Exact + Store + Planner)[X]
  type SP[X] = (Store + Planner)[X]
  type P[X] = Planner[X]

  type LV[X] = (Exec + Write + Exact)[X]
  type WE[X] = (Write + Exact)[X]

  /** one level's jobs, each where it belongs (calc through Exact, prog through Write + Exact, the rest to `exec`): for a
   * caller that is not itself a program of the engine (the Solver's instruments) */
  def level(jobs: Vector[Job], exec: Exec.Host): Vector[Result] =
    val writer = exec match { case w: Write.Host => w; case _ => Write.none }
    run(Exact.handler[Exact, Pure, Vector[Result]](Exact.standard)(
      Write.handler[WE, Exact, Vector[Result]](writer)(
        Exec.handler[LV, WE, Vector[Result]](exec)(Engine.level[LV](jobs)))))

  /** A PROGRAM OF THE ENGINE, RUN: all the handlers in one place — the orchestrator's words after a level (`planner`), the
   * store, the subsystems (`registry`), the writer of sources (the `exec` host when it is one) and the executor */
  def under[A](exec: Exec.Host, store: Store.Host, planner: Planner.Host = Planner.fixed,
      registry: Exact.Registry = Exact.standard, writer: Write.Host | Null = null)(p: => A ! App): A =
    val w = if writer != null then writer else exec match { case h: Write.Host => h; case _ => Write.none }
    run(Planner.handler[P, Pure, A](planner)(Store.handler[SP, P, A](store)(
      Exact.handler[ESP, SP, A](registry)(
        Write.handler[WESP, ESP, A](w)(
          Exec.handler[App, WESP, A](exec)(p))))))

  def execute(plan: Plan, exec: Exec.Host, limits: Limits,
      planner: Planner.Host = Planner.fixed): (Outcome, Store.Memory) =
    val st = new Store.Memory
    (under(exec, st, planner = planner)(Engine.run[App](plan, limits)), st)

  /** THE FIRST LINE OF A RUN: what made it - both models and the parameters - so a file says what it is without the
   * command line that wrote it. `isHeader` tells it from a task's answer (resume, Analyze, Trace skip it). */
  def header(plannerEndpoint: String, plannerModel: String, execEndpoint: String, execModel: String,
      phase: String, extend: Boolean, limits: Limits, tasks: Int): Json =
    Json.obj("header" -> Json.str("run"), "date" -> Json.str(java.time.OffsetDateTime.now.toString),
      "planner" -> Json.obj("endpoint" -> Json.str(plannerEndpoint), "model" -> Json.str(plannerModel),
        "grammar" -> Json.bool(Chat.grammarFor(plannerModel).isDefined)),
      "executor" -> Json.obj("endpoint" -> Json.str(execEndpoint), "model" -> Json.str(execModel)),
      "phase" -> Json.str(phase), "extend" -> Json.bool(extend),
      "limits" -> Json.obj("tokens" -> Json.num(limits.tokens), "rounds" -> Json.num(limits.rounds),
        "minLevels" -> Json.num(limits.minLevels), "retries" -> Json.num(limits.retries)),
      "tasks" -> Json.num(tasks))

  def isHeader(j: Json): Boolean = j.field("header").exists { case Json.Str(s) => s == "run"; case _ => false }

@main def orchestrate(plannerEndpoint: String, plannerModel: String, execEndpoint: String, execModel: String,
    tasksFile: String, out: String, limit: String = "1000"): Unit =
  val planner = new Chat(plannerEndpoint, plannerModel, Chat.grammarFor(plannerModel)); val exec = new Chat(execEndpoint, execModel)
  val tasks = Files.readAllLines(Path.of(tasksFile)).toArray.toList.map(_.toString).filter(_.trim.nonEmpty).take(limit.toInt).map { l =>
    val j = Json.fromText(l); (j("id").string, j("prompt").string, j("answer")("kind").string) }
  val outPath = Path.of(out)
  val done = if Files.exists(outPath) then Files.readAllLines(outPath).toArray.toList.map(_.toString).filter(_.trim.nonEmpty)
    .map(l => Json.fromText(l)("id").string).toSet else Set.empty[String]
  val w = Files.newBufferedWriter(outPath, java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND)
  // THE TRACE, by default beside the answers (a run says where each wrong answer came from): ORCH_TRACE=<file> moves
  // it, ORCH_TRACE=- writes none
  val trace = sys.env.get("ORCH_TRACE") match
    case Some("-") => None
    case Some(f) => Some(Files.newBufferedWriter(Path.of(f),
      java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND))
    case None => Some(Files.newBufferedWriter(Path.of(out + ".trace.jsonl"),
      java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND))
  // ORCH_SFT: every exchange of every task (planner and executors), for teaching small models (Distill in okay-orchestra
  // keeps those of the tasks the checker accepts)
  val sft = sys.env.get("ORCH_SFT").map(f => Files.newBufferedWriter(Path.of(f),
    java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND))
  // TWO PHASES, so a big planner and the small executors need not be in memory at once (a 35B planner beside a 4B
  // executor on a shared machine thrashes): ORCH_PHASE=plan writes the plans of the tasks to ORCH_PLANS and stops; =run
  // executes the stored plans, asking no planner; =both (the default) does each task whole. A stored plan is reused in
  // any phase.
  val phase = sys.env.getOrElse("ORCH_PHASE", "both")
  val plansPath = sys.env.get("ORCH_PLANS").map(Path.of(_))
  val stored: Map[String, (String, Int)] = plansPath.filter(Files.exists(_)).map { f =>
    Files.readAllLines(f).toArray.toList.map(_.toString).filter(_.trim.nonEmpty).map { l =>
      val j = Json.fromText(l); j("id").string -> (j("plan").string, j("tokens").int) }.toMap }.getOrElse(Map.empty)
  val plansOut = plansPath.map(f => Files.newBufferedWriter(f, java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND))
  var planTokens = 0; var execTokens = 0; var answered = 0
  for ((id, problem, kind), n) <- tasks.zipWithIndex if (if phase == "plan" then !stored.contains(id) else !done(id)) do
    val t0 = System.nanoTime()
    def attempt[A](tries: Int)(f: => A): Either[String, A] =
      try Right(f) catch case e: Exception =>
        if tries > 1 then { Thread.sleep(20000); attempt(tries - 1)(f) } else Left(s"error: ${e.getMessage}")
    val seen = scala.collection.mutable.ArrayBuffer.empty[Json]
    def tap(role: String)(s: String, u: String, r: String): Unit = seen.synchronized {
      seen += Json.obj("role" -> Json.str(role), "system" -> Json.str(s), "user" -> Json.str(u), "reply" -> Json.str(r)) }
    val (plannerT, execT) = if sft.isDefined then (planner.tapped(tap("planner")), exec.tapped(tap("executor"))) else (planner, exec)
    val (planned, pt) = stored.get(id).map((text, t) => (PlanJson.parse(text), t)).getOrElse {
      if phase == "run" then (Left("no stored plan"), 0)
      else attempt(3)(Planning.plan(plannerT, problem, kind)) match
        case Right(r) =>
          r._1.foreach(pl => plansOut.foreach { pw =>
            pw.write(Json.obj("id" -> Json.str(id), "plan" -> Json.str(Render.plan(pl).render), "tokens" -> Json.num(r._2)).render + "\n")
            pw.flush() })
          r
        case Left(e) => (Left(e), 0) }
    planTokens += pt
    if phase == "plan" then System.err.println(f"[${n + 1}/${tasks.size}] $id: planned (${planned.fold(w => "no plan: " + w.take(80), pl => s"${pl.nodes.size} nodes")}, $pt tokens)")
    else
      var traced: Json = null
      val (answer, et, nodes, ending) = planned match
        case Left(why) => ("", 0, 0, s"no plan: ${why.take(120)}")
        case Right(plan) =>
          val (o, _) = Run.execute(plan, new RemoteExec(execT, problem), Planning.limits)
          val a = o.answer.map(r => Value.text(r.value)).getOrElse("")
          def value(v: Value): String = Value.text(v)
          traced = Json.obj("id" -> Json.str(id), "ending" -> Json.str(o.ending.toString), "answer" -> Json.str(a),
            "nodes" -> Json.Arr(plan.nodes.map { nd =>
              val r = o.results.get(nd.id)
              Json.obj("id" -> Json.str(nd.id.toString), "kind" -> Json.str(nd.kind.toString),
                "how" -> Json.str(nd.how.toString), "goal" -> Json.str(nd.goal),
                "deps" -> Json.Arr(nd.deps.map(d => Json.str(d.toString)).toVector),
                "status" -> Json.str(r.map(_.status.toString).getOrElse("-")),
                "value" -> Json.str(r.map(x => value(x.value)).getOrElse("")),
                "tokens" -> Json.num(r.map(_.tokens).getOrElse(0)),
                "trace" -> Json.str(r.map(_.trace.take(3000)).getOrElse("")))
            }))
          (a, o.spent, plan.nodes.size, o.ending.toString)
      execTokens += et; if answer.nonEmpty then answered += 1
      sft.foreach { sw => sw.write(Json.obj("id" -> Json.str(id), "exchanges" -> Json.Arr(seen.toVector)).render + "\n"); sw.flush() }
      trace.foreach { tw =>
        val line = if traced != null then traced
          else Json.obj("id" -> Json.str(id), "ending" -> Json.str(ending), "answer" -> Json.str(answer),
            "nodes" -> Json.Arr(Vector.empty[Json]))
        tw.write(line.render + "\n"); tw.flush()
      }
      w.write(Json.obj("id" -> Json.str(id), "answer" -> Json.str(answer), "tokens" -> Json.num(pt + et), "planner" -> Json.num(pt),
        "executors" -> Json.num(et), "nodes" -> Json.num(nodes), "ending" -> Json.str(ending)).render + "\n"); w.flush()
      System.err.println(f"[${n + 1}/${tasks.size}] $id: $answer ($ending, $nodes nodes, planner $pt + executors $et tokens, ${(System.nanoTime() - t0) / 1e9}%.0f s)")
  w.close()
  trace.foreach(_.close())
  sft.foreach(_.close())
  System.err.println(s"done: $answered answered; tokens planner $planTokens, executors $execTokens")
