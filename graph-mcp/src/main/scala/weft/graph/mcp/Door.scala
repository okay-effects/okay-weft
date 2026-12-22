package weft.graph.mcp

import okay.effects.json.Json
import okay.effects.machine.Machine
import okay.effects.{Sum, Void}
import okay.mcp.{Link, Servers, ToolCall, ToolResult, ToolSpec}
import weft.graph.*

/** THE AGENT'S DOOR (SPEC §17): the inference graph's operations as MCP tools over stdio (`weft graph mcp`), on okay-mcp — the same
 * operations as the command line (`weft graph`), on `Ops`. An agent can hand a problem over (`graph_solve`: a planner model writes
 * the plan, small models and exact tools run it) or write the plan itself (`graph_run`: the agent is the orchestrator) and read back
 * a short, structured answer; the whole reasoning of any node stays on disk until `graph_recall` asks for it. */
object Door:
  val servers = Servers()(Machine)
  import Machine.*
  type L[X] = Sum[Void, Link, X]

  private def string(name: String, about: String) = name -> Json.obj("type" -> Json.Str("string"), "description" -> Json.Str(about))
  private def integer(name: String, about: String) = name -> Json.obj("type" -> Json.Str("integer"), "description" -> Json.Str(about))
  private def schema(required: Vector[String], props: (String, Json)*) =
    Json.obj("type" -> Json.Str("object"), "properties" -> Json.obj(props*), "required" -> Json.Arr(required.map(Json.Str(_))))

  private val wait = integer("wait_seconds", "how long to wait for the end (default 60); a longer run is followed with graph_status")
  private val tokensArg = integer("tokens", "the budget of tokens for the whole plan (default 40000)")

  val info: String =
    """The inference graph: a problem is split into small steps (nodes) that small local models and exact tools carry out, level by
      |level, with bounded contexts; only short structured results come back, the whole reasoning of a node stays on disk.
      |A plan is JSON: {"nodes":[{"id","kind","goal","deps","schema","how","budget"}]}.
      |  kind: derive | check | merge | assume | answer (exactly one answer node, the last; never how=model).
      |  how: model (a small model does the goal; it sees the problem and the results of the deps) | calc (the goal is an arithmetic
      |       expression over the deps' values written $id: exact; + - * / ^ ( ) sqrt ln exp abs min max) | vote (majority or median of
      |       the deps, for several independent routes to one quantity) | pick (the last dep's value).
      |  schema: number | text | choice:a,b (or {"type":"number","unit":"ms"}).
      |Rules the engine keeps: unique ids, deps only earlier, no cycles, an answer node that is not a model, calc goals that parse over
      |their own deps, a token budget (default 40000), at least 2 levels. A result that does not fit its schema is retried once.
      |Use model nodes to READ the problem and choose or apply a formula; use calc for ALL arithmetic. Statuses: Proved, Refuted (a check
      |said no), Failed (a dependency or the node failed); look into a Failed or doubtful node with graph_recall.""".stripMargin

  /** THE TOOLS LISTED: the loop's first and alone, the orchestrator before it (graph_*) only with WEFT_DOOR_GRAPH=1 —
   * an agent offered both called graph_solve and polled graph_status for 30 minutes on a puzzle the loop solves in
   * one call (okay-orchestra RESULTS "agent-light"). A hidden tool still answers when called by name */
  def graphShown: Boolean = sys.env.get("WEFT_DOOR_GRAPH").contains("1")
  def specs: List[ToolSpec] = loopSpecs ++ (if graphShown then graphSpecs else Nil)

  val graphSpecs: List[ToolSpec] = List(
    ToolSpec("graph_info", "How the inference graph works, the plan's JSON format and the rules the engine keeps. Read this once before writing a plan.",
      schema(Vector.empty)),
    ToolSpec("graph_solve", "Hand a problem to the local planner model: it writes a plan, small models and exact tools run it. Returns the answer, " +
      "the tokens spent and each node's result; or the run id when it takes longer than wait_seconds (then graph_status).",
      schema(Vector("problem"), string("problem", "the whole problem, with the data it needs"), tokensArg, wait)),
    ToolSpec("graph_plan", "Only the plan the planner model would write for a problem (JSON), not run: read it, change it, run it with graph_run.",
      schema(Vector("problem"), string("problem", "the problem"))),
    ToolSpec("graph_run", "Run a plan you wrote (you are the orchestrator): the engine checks it against its rules, runs it a level at a time and " +
      "returns the answer and results. `problem` is the original problem, which the executors also see.",
      schema(Vector("plan", "problem"), string("plan", "the plan, JSON (see graph_info)"), string("problem", "the problem"), tokensArg, wait)),
    ToolSpec("graph_status", "Where a run stands (planning, running, done, failed) and its result once it has one.",
      schema(Vector("run"), string("run", "the run id graph_solve or graph_run returned"))),
    ToolSpec("graph_recall", "The whole reasoning of one node of a run, from disk — when a result is doubtful.",
      schema(Vector("run", "node"), string("run", "the run id"), string("node", "the node's id"))),
    ToolSpec("graph_runs", "The runs kept, the newest first.", schema(Vector.empty)))

  val loopSpecs: List[ToolSpec] = List(
    ToolSpec("loop_solve", "Solve a task by the LOOP — CALL IT FIRST for any task whose answer is a number, a unit, " +
      "a count, a value read off a table, a program's output or one choice among options: do not work it out in your " +
      "head first (an agent's own arithmetic slips; this answer is exact). The model writes the task as a typed " +
      "model, it is validated against the prose, then an exact solver answers (or, for a table, queries run " +
      "exactly) and checks refute or prove. Give it the task's whole text as it was asked. Returns the answer, " +
      "why (proved " +
      "by a solver, or by a model check, said so), the cycles, tokens and the trace's directory; or the run id to " +
      "follow with loop_status. A refusal (state exited) is the loop saying it could not prove an answer: no guess. " +
      "Report the answer and the numbers in `because` as they came back: they are exact; do not recompute or round " +
      "them again in your own words.",
      schema(Vector("problem"), string("problem", "the whole task, with all its data and what it asks"),
        integer("wait_seconds",
          "how long to wait for the end (default 100, under a client's own call timeout: okay-agent " +
          "gives up at 120 s); a longer run is followed with loop_status"))),
    ToolSpec("loop_status", "Where a loop run stands (running, answered, exited) and its result once it has one: it " +
      "WAITS for the end up to wait_seconds, so call it once and again only if it still says running.",
      schema(Vector("run"), string("run", "the run id loop_solve returned"),
        integer("wait_seconds", "how long to wait for the end (default 100)"))))

  private def arg(c: ToolCall, k: String): Option[String] = c.arguments match
    case o: Json.Obj => o.get(k).collect { case Json.Str(s) => s; case Json.Num(n) => n.toString }
    case _ => None
  private def int(c: ToolCall, k: String): Option[Int] = arg(c, k).flatMap(_.toDoubleOption).map(_.toInt)

  /** a run started, waited for up to `wait` seconds: its state with the result, or the run id to follow */
  private def started(c: ToolCall, f: Disk => Json): ToolResult =
    val (d, t) = Ops.start(f)
    t.join(int(c, "wait_seconds").getOrElse(60) * 1000L)
    ToolResult.text(Json.pretty(Ops.state(d.dir.getFileName.toString)))

  def answer(c: ToolCall): ToolResult =
    def need(k: String) = arg(c, k).getOrElse(sys.error(s"$k is required"))
    try c.name match
      case "graph_info" => ToolResult.text(info)
      case "graph_solve" =>
        val problem = need("problem"); val m = Ops.defaults()
        started(c, Ops.solve(problem, m, int(c, "tokens"), _))
      case "graph_plan" => ToolResult.text(Json.pretty(Ops.plan(need("problem"), Ops.defaults())))
      case "graph_run" =>
        Ops.parse(need("plan")) match
          case Left(e) => ToolResult.error(Json.pretty(e))
          case Right(plan) => val problem = need("problem"); val m = Ops.defaults(); started(c, Ops.execute(plan, problem, m, int(c, "tokens"), _, 0))
      case "graph_status" => ToolResult.text(Json.pretty(Ops.state(need("run"))))
      case "graph_recall" => ToolResult.text(Json.pretty(Ops.trace(need("run"), need("node"))))
      case "graph_runs" => ToolResult.text(Json.pretty(Ops.runs()))
      case "loop_solve" =>
        val wait = int(c, "wait_seconds").getOrElse(100) * 1000L
        ToolResult.text(Json.pretty(loop.LoopDoor.solve(need("problem"), wait)))
      case "loop_status" =>
        ToolResult.text(Json.pretty(loop.LoopDoor.follow(need("run"), int(c, "wait_seconds").getOrElse(100) * 1000L)))
      case other => ToolResult.error(s"no tool $other")
    catch case e: Exception => ToolResult.error(Option(e.getMessage).getOrElse(e.toString))

  val tools: servers.Tools[L] = new servers.Tools[L]:
    def list: List[ToolSpec] ! L = pure(specs)
    def call(c: ToolCall): ToolResult ! L = pure(answer(c))

  def serve(): Unit =
    val server = servers.Server[L]("weft-graph", "0.1.0", tools, instructions = Some(
      "Hand a problem to a local inference graph (planner model + small executors + exact tools) or write a plan yourself; " +
        "read graph_info first. Or hand a word problem to the loop (loop_solve): a typed model of the task, " +
        "validated, answered by an exact solver where one exists. Answers come back short and structured; recall a " +
        "node's reasoning " +
        "only when in doubt."))
    Machine.run(servers.links.stdio(servers.serve[L](server)))

object Serve:
  def main(args: Array[String]): Unit = Door.serve()
