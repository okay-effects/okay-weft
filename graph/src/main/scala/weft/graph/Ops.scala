package weft.graph

import okay.effects.json.Json
import okay.scala3.*

import java.nio.file.{Files, Path}

/** THE OPERATIONS of the inference graph (SPEC §17), as functions from values to JSON: the command line (`Cli`) and the MCP door
 * are two doors on these. A run lives in a directory (`Disk`) from its first moment: `status.json` says where it stands
 * (planning, running, done, failed), `result.json` is its end, so a caller that did not wait reads them. */
object Ops:
  final case class Models(planner: Chat, executor: Chat)

  def defaults(planner: Option[(String, String)] = None, exec: Option[(String, String)] = None): Models =
    val p = planner.getOrElse((sys.env.getOrElse("WEFT_PLANNER_URL", "http://127.0.0.1:8090"),
      sys.env.getOrElse("WEFT_PLANNER_MODEL", "mlx-community/Qwen4-35B-A3B-oQ4e-mtp")))
    val e = exec.getOrElse((sys.env.getOrElse("WEFT_EXEC_URL", "http://127.0.0.1:8091"),
      sys.env.getOrElse("WEFT_EXEC_MODEL", "mlx-community/Qwen3.5-4B-MLX-4bit")))
    Models(new Chat(p._1, p._2, Chat.grammarFor(p._2)), new Chat(e._1, e._2))

  private def limitsOf(tokens: Option[Int]): Limits = tokens.fold(Planning.limits)(t => Planning.limits.copy(tokens = t))

  private def write(d: Disk, name: String, j: Json): Unit = Files.writeString(d.dir.resolve(name), Json.pretty(j))
  private def status(d: Disk, state: String, more: (String, Json)*): Unit =
    write(d, "status.json", Json.obj((Vector("state" -> Json.str(state), "at" -> Json.str(java.time.Instant.now.toString)) ++ more)*))

  /** a plan, run: the results as JSON (also in the run's directory) */
  def execute(plan: Plan, problem: String, m: Models, tokens: Option[Int], d: Disk, plannerTokens: Int): Json =
    d.savePlan(plan, problem); status(d, "running", "nodes" -> Json.num(plan.nodes.size))
    val limits = limitsOf(tokens)
    val remote = new RemoteExec(m.executor, problem)
    val out = run(Planner.handler[Run.P, Pure, Outcome](Planner.fixed)(Store.handler[Run.SP, Run.P, Outcome](d)(
      Exact.handler[Run.ESP, Run.SP, Outcome](Exact.standard)(
        Write.handler[Run.WESP, Run.ESP, Outcome](remote)(
          Exec.handler[Run.App, Run.WESP, Outcome](remote)(Engine.run[Run.App](plan, limits)))))))
    val res = Json.obj("run" -> Json.str(d.dir.getFileName.toString), "ending" -> Json.str(out.ending.toString),
      "answer" -> out.answer.map(a => Render.value(a.value)).getOrElse(Json.Null),
      "tokens" -> Json.obj("planner" -> Json.num(plannerTokens), "executors" -> Json.num(out.spent)),
      "rounds" -> Json.num(out.rounds), "dir" -> Json.str(d.dir.toString),
      "nodes" -> Json.Arr(plan.nodes.flatMap(n => out.results.get(n.id)).map(r => Render.result(r).without("claims")).toVector))
    write(d, "result.json", res); status(d, "done", "ending" -> Json.str(out.ending.toString)); res

  /** a problem planned by the planner model, then run */
  def solve(problem: String, m: Models, tokens: Option[Int], d: Disk): Json =
    Files.writeString(d.dir.resolve("problem.txt"), problem); status(d, "planning")
    val (p, pt) = Planning.plan(m.planner, problem)
    p match
      case Right(plan) => execute(plan, problem, m, tokens, d, pt)
      case Left(why) =>
        val res = Json.obj("run" -> Json.str(d.dir.getFileName.toString), "ending" -> Json.str("NoPlan"), "why" -> Json.str(why),
          "tokens" -> Json.obj("planner" -> Json.num(pt)))
        write(d, "result.json", res); status(d, "failed", "why" -> Json.str(why)); res

  /** the same, in the background: the run's directory at once, the work on a thread (`join` waits; a failure is written) */
  def start(f: Disk => Json): (Disk, Thread) =
    val d = Disk.fresh()
    val job: Runnable = () =>
      try { f(d); () } catch case e: Throwable =>
        val why = Option(e.getMessage).getOrElse(e.toString)
        write(d, "result.json", Json.obj("ending" -> Json.str("Error"), "why" -> Json.str(why))); status(d, "failed", "why" -> Json.str(why))
    val t = new Thread(job, "weft-graph-run")
    t.setDaemon(true); t.start(); (d, t)

  def plan(problem: String, m: Models): Json =
    val (p, pt) = Planning.plan(m.planner, problem)
    p match
      case Right(pl) => Json.obj("plan" -> Render.plan(pl), "tokens" -> Json.num(pt))
      case Left(why) => Json.obj("ending" -> Json.str("NoPlan"), "why" -> Json.str(why), "tokens" -> Json.num(pt))

  /** where a run stands, and its result once there is one */
  def state(run: String): Json =
    val d = Disk.root.resolve(run)
    def read(n: String): Option[Json] = Option(d.resolve(n)).filter(Files.exists(_)).map(f => Json.fromText(Files.readString(f)))
    if !Files.isDirectory(d) then Json.obj("run" -> Json.str(run), "state" -> Json.str("unknown"))
    else
      val st = read("status.json").getOrElse(Json.obj("state" -> Json.str("unknown")))
      Json.Obj((Vector("run" -> Json.str(run)) ++ st.record ++ read("result.json").map("result" -> _).toVector))

  def trace(run: String, node: String): Json =
    val t = Disk.root.resolve(run).resolve("nodes").resolve(node.replaceAll("[^A-Za-z0-9_.-]", "_") + ".trace")
    Json.obj("run" -> Json.str(run), "node" -> Json.str(node), "trace" -> Json.str(if Files.exists(t) then Files.readString(t) else "(no such node)"))

  def runs(): Json =
    val rs = if Files.isDirectory(Disk.root) then Files.list(Disk.root).toArray.map(p => Path.of(p.toString).getFileName.toString).sorted.reverse.take(30) else Array.empty[String]
    Json.obj("runs" -> Json.Arr(rs.toVector.map(Json.str)))

  /** a plan an agent wrote: parsed and checked, or why not */
  def parse(planJson: String): Either[Json, Plan] =
    PlanJson.parse(planJson) match
      case Left(why) => Left(Json.obj("ending" -> Json.str("BadPlan"), "why" -> Json.str(why)))
      case Right(plan) =>
        val v = plan.check(Planning.limits)
        if v.nonEmpty then Left(Json.obj("ending" -> Json.str("Rejected"), "why" -> Json.str(v.mkString("; ")))) else Right(plan)
