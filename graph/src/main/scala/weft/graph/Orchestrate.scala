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
  /** the plan's size cap: how many nodes the planner may write (a granularity knob, ORCH_MAX_NODES; 4 by default -
   * coarser nodes, and the A/B against 8 is ORCH_MAX_NODES=8) */
  def maxNodes: Int = sys.env.get("ORCH_MAX_NODES").flatMap(_.toIntOption).filter(_ > 0).getOrElse(4)

  /** the planner's instructions; `nodes` is the plan's size cap (4 against 8 is the granularity A/B) */
  def systemFor(nodes: Int): String =
    """You are the ORCHESTRATOR. You do not solve the task yourself: you write a PLAN as JSON that small executor models and
      |exact tools carry out. Reply with the JSON object only.
      |
      |{"nodes":[{"id":"n1","kind":"derive","how":"model","deps":[],"schema":"number","goal":"..."}, ...]}
      |
      |kind: derive (a step), check (verify a claim; schema choice:yes,no), merge, answer (the final node: exactly one).
      |how: "model" (a small model does the goal; it sees the original problem and the results of the deps),
      |@@TOOLS@@
      |     "vote" (the deps compute the same quantity by independent routes; the majority or the median is taken),
      |     "pick" (the value of the last dep).
      |schema: number | text | choice:a,b,c.
      |FEW nodes, each a whole step: at most @@NODES@@ nodes, and fewer is better. A goal is SELF-SUFFICIENT: it repeats
      |every number it needs (from the problem, not only from a $id), says what the node must produce, and never is just
      |a $id. A "calc" node's goal is ONLY an arithmetic expression over numbers and $ids (e.g. "$a * $b / 2"), never
      |words: a step that needs words is a "model" node.
      |Write the JSON compact (no spaces, no line breaks), the keys of a node in this order: id, kind, how, deps, schema, goal.
      |Rules: ids unique; deps only earlier ids; no cycles; at least two levels; the answer node is how=calc,
      |vote or pick, never model, and its schema is what the problem asks for (a number, or a word/name as text).
      |THE ANSWER MUST REST ON A PROOF: somewhere in what it depends on (or itself, when it votes) there is a check
      |node or a vote node - a chain of model steps ending in the answer is refused. A check verifies a step; a vote
      |takes two independent routes to the same quantity.
      |WHEN UNSURE, the smallest accepted plan is two exact routes of the same number and a vote (no model check needed):
      |{"nodes":[{"id":"r1","kind":"derive","how":"calc","deps":[],"schema":"number","goal":"<the expression one way>"},
      |{"id":"r2","kind":"derive","how":"calc","deps":[],"schema":"number","goal":"<the same quantity another way>"},
      |{"id":"ans","kind":"answer","how":"vote","deps":["r1","r2"],"schema":"number","goal":""}]}
      |A "prog" node computes by itself everything it is told: put ALL the numbers and the final question in its
      |goal, so that its value is the answer's value (a unit conversion or rounding asked for is part of the goal);
      |do not split one computation between prog and calc.
      |Use "model" nodes only to READ the problem (extract a quantity, choose a formula); use "calc" for ALL
      |arithmetic once the numbers are known. For a HARD quantity give two independent routes (different methods,
      |neither resting on the other) and a "vote" node over them: a vote needs at least two routes.
      |A READER is a "model" node with schema choice:a,b,c: it reads the problem and says ONE of them, and the endpoint
      |decodes ONLY those (it cannot say anything else), so the symbol is sure. The options are the possible ANSWERS
      |themselves (choice:91,97,99, choice:yes,no, choice:linear,quadratic,exponential), never placeholders like a,b,c.
      |Use one to fix a reading, a formula or a route; a node after it uses the picked value as $id (pick passes it on,
      |a number schema reads a number out of it; a prog goal takes it as a variable, a model goal as context), then a
      |check or a vote, then the answer.
      |A ROUTE node (how route) sends on the result of ONE of its deps: its first dep is a reader whose options are the
      |ids of the others, and its value is the one the symbol names (the others run too, only the named one is passed
      |on). Use it when the reading decides which subagent's work counts.
      |
      |Example, problem "A shop sells at 40 with unit cost 25 and fixed costs 30000; units to break even?":
      |{"nodes":[{"id":"margin","kind":"derive","how":"model","deps":[],"schema":"number","goal":"the margin per unit: selling price 40 minus unit cost 25"},
      |{"id":"units","kind":"derive","how":"calc","deps":["margin"],"schema":"number","goal":"30000/$margin"},
      |{"id":"checked","kind":"check","how":"model","deps":["units"],"schema":"choice:yes,no","goal":"is $units = 30000/(40-25) right?"},
      |{"id":"ans","kind":"answer","how":"pick","deps":["checked","units"],"schema":"number","goal":""}]}
      |
      |Example, problem "What is 17% of 240?" (a hard quantity: two routes, voted):
      |{"nodes":[{"id":"r1","kind":"derive","how":"calc","deps":[],"schema":"number","goal":"240*17/100"},
      |{"id":"r2","kind":"derive","how":"calc","deps":[],"schema":"number","goal":"0.17*240"},
      |{"id":"ans","kind":"answer","how":"vote","deps":["r1","r2"],"schema":"number","goal":""}]}
      |
      |Example, problem "A program: x = 64; repeat 22 times: if x is even then x = x / 2 else x = x * 5 + 1; then print x":
      |{"nodes":[{"id":"run","kind":"derive","how":"prog","deps":[],"schema":"number","goal":"start x = 64; 22 times: if x is even x = x//2 else x = x*5+1; the final x"},
      |{"id":"checked","kind":"check","how":"model","deps":["run"],"schema":"choice:yes,no","goal":"trace the first three steps by hand and confirm them"},
      |{"id":"ans","kind":"answer","how":"pick","deps":["checked","run"],"schema":"number","goal":""}]}""".stripMargin
      .replace("@@NODES@@", nodes.toString)
      .replace("@@TOOLS@@", Exact.standard.systems.map(l => "     \"" + l.name + "\" (" + l.use + "),").mkString("\n"))

  val system: String = systemFor(maxNodes)

  val limits: Limits = Limits(tokens = 40000, rounds = 8, minLevels = 2, retries = 1, maxNodes = Some(maxNodes))

  /** the orchestrator's rules with the plan as a proof: the answer must rest on a check or a vote. A fallback chain of
   * thought (planning failed) is not held to it - it is a weak run, not no run. */
  val proof: Limits = limits.copy(proof = true)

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

  /** the plan's size against the cap: a node over it is refused, so a granularity A/B (4 against 8) is enforced */
  def tooMany(p: Plan, cap: Int = maxNodes): List[Violation] =
    if p.nodes.size > cap then List(Violation.TooManyNodes(p.nodes.size, cap)) else Nil

  /** the answer node's schema: what the task asks for, else what the last step gives (a pick takes its value) */
  def answerSchema(kind: String, from: Schema): Schema = kind match
    case "num" | "ints" => Schema.Number("")
    case "str" => Schema.Text
    case _ => from

  /** THE PLAN MADE RUNNABLE: only what is unambiguously missing is added - an answer node after the last step (or a
   * solve node when there is no step at all, an answer with nothing before it resting on it), the first of two nodes
   * with one id, no dependency on a node that is not in the plan. It invents no content; the rules are checked again
   * after it. */
  def repair(p: Plan, problem: String = "", kind: String = ""): Plan =
    val seen = scala.collection.mutable.Set.empty[Id]
    val unique = p.nodes.filter(n => seen.add(n.id))
    val ids = unique.map(_.id).toSet
    val known = unique.map(n => n.copy(deps = n.deps.filter(ids.contains)))
    val solve = if !known.exists(_.kind != Kind.Answer) && problem.nonEmpty then
      Some(Node(Id("solve"), Kind.Derive, problem, Nil, Schema.Text, 1500, How.Model("executor"))) else None
    // an answer with nothing before it rests on the solve node, so the plan has two levels
    val wired = known.map { n =>
      if n.kind == Kind.Answer && n.deps.isEmpty then n.copy(deps = solve.toList.map(_.id)) else n }
    val steps = solve.toVector ++ wired
    val from = steps.filter(_.kind != Kind.Answer).lastOption.map(_.schema).getOrElse(Schema.Text)
    val answer = Node(Id("answer"), Kind.Answer, "", steps.lastOption.toList.map(_.id), answerSchema(kind, from), 0,
      How.Code("pick"))
    Plan(if steps.exists(_.kind == Kind.Answer) then steps else steps :+ answer)

  /** THE PLAN WHEN THE PLANNER CANNOT WRITE ONE: solve the problem in one node and pick it - a chain of thought as a
   * two-node plan, so a planning failure is a weak run, not no run at all */
  def fallback(problem: String, kind: String): Plan =
    val solve = Node(Id("solve"), Kind.Derive, problem, Nil, Schema.Text, 1500, How.Model("executor"))
    val answer = Node(Id("answer"), Kind.Answer, "", List(solve.id), answerSchema(kind, Schema.Text), 0,
      How.Code("pick"))
    Plan(Vector(solve, answer))

  /** the plan a model writes for a problem; one more try with what was wrong, then the reason it failed */
  def plan(chat: Chat, problem: String, kind: String = ""): (Either[String, Plan], Int) =
    def once(user: String): (Either[String, Plan], Int) =
      val (text, tokens) = chat.ask(system, user, 6000,
        if Exact.standard(BookSystem.name).isEmpty then kind else s"$kind+${BookSystem.name}")
      val r = PlanJson.parse(text).map(p => promote(demote(repair(p, problem, kind)))).flatMap { p =>
        // the size cap is in `proof` (a Limits), so `check` holds it too; the answer must rest on a proof
        val v = p.check(proof) ++ answerKind(p, kind)
        if v.isEmpty then Right(p) else Left("the plan breaks the rules: " + v.mkString("; "))
      }
      (r, tokens)
    val said = kindWords(kind)
    val task = s"Problem:\n$problem" + (if said.isEmpty then "" else s"\n\nThe answer is $said.")
    // up to three tries, each told what was wrong with the last; a syntax error is told to write one compact object
    var told = task; var spent = 0; var tries = 0; var out: Either[String, Plan] = Left("no attempt")
    while tries < 3 && out.isLeft do
      tries += 1
      val (r, t) = once(told)
      spent += t; out = r
      out match
        case Left(why) =>
          told = s"$task\n\nYour previous plan was refused: $why. " +
            (if why.startsWith("JSON") || why.startsWith("no JSON") then
              "Reply with ONE compact JSON object and nothing else: no trailing comma, every bracket closed."
            else if why.contains("UnprovedAnswer") then
              "The answer must rest on a check or a vote node: add one (a check that verifies the last step, " +
                "or a vote over two routes)."
            else "Write a corrected plan.")
        case Right(_) => ()
    (out, spent)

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

  /** THE FIRST LINE OF A RUN (the shape agreed in RESULTS.md): what made it - both models and the limit - so a run is
   * reproducible from itself. It has no `id`; `isHeader` is how a reader (resume, Analyze, Trace) tells it from a task. */
  def header(plannerModel: String, execModel: String, limit: Int): Json =
    Json.obj("run" -> Json.str("orchestrator"), "planner" -> Json.str(plannerModel),
      "executor" -> Json.str(execModel), "limit" -> Json.num(limit),
      "at" -> Json.str(java.time.Instant.now.toString), "version" -> Json.num(1))

  def isHeader(j: Json): Boolean = j.field("id").isEmpty

  /** the ids an answers file already holds (a resumed run skips them); its header is not one, and neither is a task that
   * ended in an `error` (a service that was restarted under it: it is run again) */
  def done(path: Path): Set[String] =
    if !Files.exists(path) then Set.empty
    else Files.readAllLines(path).toArray.toList.map(_.toString).filter(_.trim.nonEmpty)
      .map(l => Json.fromText(l)).filterNot(isHeader).filterNot(failed).map(j => j("id").string).toSet

  def failed(j: Json): Boolean = j.field("ending").exists { case Json.Str(e) => e.startsWith("error"); case _ => false }

@main def orchestrate(plannerEndpoint: String, plannerModel: String, execEndpoint: String, execModel: String,
    tasksFile: String, out: String, limit: String = "1000"): Unit =
  val planner = Chat.planner(plannerEndpoint, plannerModel)
  // a Weft-served planner does not take the gateway's model slot, so the executors keep their model; otherwise one
  // gateway holds one big model and the executors run as the planner's (the stronger role)
  val exec = if planner.model.startsWith("weft/") then new Chat(execEndpoint, execModel)
    else Chat.oneModel(planner, execEndpoint, execModel)
  val tasks = Files.readAllLines(Path.of(tasksFile)).toArray.toList.map(_.toString).filter(_.trim.nonEmpty).take(limit.toInt).map { l =>
    val j = Json.fromText(l); (j("id").string, j("prompt").string, j("answer")("kind").string) }
  val outPath = Path.of(out)
  val fresh = !Files.exists(outPath) || Files.size(outPath) == 0
  val done = Run.done(outPath)
  val w = Files.newBufferedWriter(outPath, java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND)
  // TWO PHASES, so a big planner and the small executors need not be in memory at once (a 35B planner beside a 4B
  // executor on a shared machine thrashes): ORCH_PHASE=plan writes the plans of the tasks to ORCH_PLANS and stops; =run
  // executes the stored plans, asking no planner; =both (the default) does each task whole. A stored plan is reused in
  // any phase.
  val phase = sys.env.getOrElse("ORCH_PHASE", "both")
  // ORCH_EXTEND=0 keeps the plan as it was planned; by default the planner is asked after each level whether to change
  // it (only in the both phase: a plan or run phase has no planner to ask)
  val extend = sys.env.get("ORCH_EXTEND").forall(_ != "0") && phase == "both"
  // THE RUN'S FIRST LINE: the models and the limit; a resumed run and the readers (Analyze, Trace) skip it
  val h = Run.header(planner.model, exec.model, limit.toInt)
  if fresh then
    w.write(h.render + "\n")
    w.flush()
  // THE TRACE, by default beside the answers (a run says where each wrong answer came from): ORCH_TRACE=<file> moves
  // it, ORCH_TRACE=- writes none
  val tracePath = sys.env.get("ORCH_TRACE") match
    case Some("-") => None
    case Some(f) => Some(Path.of(f))
    case None => Some(Path.of(out + ".trace.jsonl"))
  val traceFresh = tracePath.exists(f => !Files.exists(f) || Files.size(f) == 0)
  val trace = tracePath.map(f => Files.newBufferedWriter(f,
    java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND))
  if traceFresh then trace.foreach { tw => tw.write(h.render + "\n"); tw.flush() }
  // ORCH_SFT: every exchange of every task (planner and executors), for teaching small models (Distill in okay-orchestra
  // keeps those of the tasks the checker accepts)
  val sft = sys.env.get("ORCH_SFT").map(f => Files.newBufferedWriter(Path.of(f),
    java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND))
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
      // a planner that could not write a plan (or a stored one that does not parse) still gets a run: the fallback
      val (plan, fellBack) = planned match
        case Right(p) => (p, "")
        case Left(why) => (Planning.fallback(problem, kind), s"fallback (${why.take(100)}): ")
      val extender = new RemotePlanner(plannerT, problem)
      // the plan as a proof, unless this is the fallback (a chain of thought, not a plan)
      val rules = if fellBack.isEmpty then Planning.proof else Planning.limits
      val (o, _) = Run.execute(plan, new RemoteExec(execT, problem), rules,
        if extend then extender else Planner.fixed)
      val extended = extender.spent
      val answer = o.answer.map(r => Value.text(r.value)).getOrElse("")
      val ending = fellBack + o.ending.toString
      def value(v: Value): String = Value.text(v)
      val traced = Json.obj("id" -> Json.str(id), "ending" -> Json.str(ending), "answer" -> Json.str(answer),
        "extensions" -> Json.num(o.extensions), "refused" -> Json.num(o.refusedExtensions.size),
        "nodes" -> Json.Arr(o.plan.nodes.map { nd =>
          val r = o.results.get(nd.id)
          Json.obj("id" -> Json.str(nd.id.toString), "kind" -> Json.str(nd.kind.toString),
            "how" -> Json.str(nd.how.toString), "goal" -> Json.str(nd.goal),
            "deps" -> Json.Arr(nd.deps.map(d => Json.str(d.toString)).toVector),
            "status" -> Json.str(r.map(_.status.toString).getOrElse("-")),
            "value" -> Json.str(r.map(x => value(x.value)).getOrElse("")),
            "tokens" -> Json.num(r.map(_.tokens).getOrElse(0)),
            "trace" -> Json.str(r.map(_.trace.take(3000)).getOrElse("")))
        }))
      planTokens += extended
      execTokens += o.spent; if answer.nonEmpty then answered += 1
      sft.foreach { sw => sw.write(Json.obj("id" -> Json.str(id), "exchanges" -> Json.Arr(seen.toVector)).render + "\n"); sw.flush() }
      trace.foreach { tw => tw.write(traced.render + "\n"); tw.flush() }
      val nodes = o.plan.nodes.size
      w.write(Json.obj("id" -> Json.str(id), "answer" -> Json.str(answer),
        "tokens" -> Json.num(pt + extended + o.spent), "planner" -> Json.num(pt + extended),
        "executors" -> Json.num(o.spent), "nodes" -> Json.num(nodes),
        "extensions" -> Json.num(o.extensions), "ending" -> Json.str(ending)).render + "\n")
      w.flush()
      System.err.println(f"[${n + 1}/${tasks.size}] $id: $answer ($ending, $nodes nodes, ${o.extensions} extensions, " +
        f"planner ${pt + extended} + executors ${o.spent} tokens, ${(System.nanoTime() - t0) / 1e9}%.0f s)")
  w.close()
  trace.foreach(_.close())
  sft.foreach(_.close())
  System.err.println(s"done: $answered answered; tokens planner $planTokens, executors $execTokens")
