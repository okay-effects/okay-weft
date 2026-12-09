package weft.graph

import okay.effects.json.Json
import okay.scala3.*

import java.nio.file.{Files, Path}

/** `weft graph`: the inference graph from the command line (SPEC §17). JSON on stdout, so an agent (a skill, an MCP door) reads it.
 *   weft graph solve "<problem>" | solve --file f | solve -          plan it with the planner model, run it
 *   weft graph plan "<problem>"                                      the plan only
 *   weft graph run <plan.json> --problem "<problem>"                 run a plan written elsewhere (by an agent)
 *   weft graph show <run> [node]                                     a run's results, or one node's whole trace
 *   weft graph runs                                                  the runs kept
 * flags: --planner URL MODEL (default WEFT_PLANNER_URL / WEFT_PLANNER_MODEL, else okay-mlx :8090), --exec URL MODEL (WEFT_EXEC_URL /
 * WEFT_EXEC_MODEL, else :8091 and Qwen3.5-4B), --tokens N (the plan's budget, 40000) */
object Cli:
  private def flag(args: List[String], name: String, n: Int = 1): Option[List[String]] =
    val i = args.indexOf(name); if i >= 0 && i + n < args.size + 0 && i + n <= args.size - 0 then Some(args.slice(i + 1, i + 1 + n)) else None

  private def planner(args: List[String]): Chat = flag(args, "--planner", 2) match
    case Some(List(u, m)) => new Chat(u, m)
    case _ => new Chat(sys.env.getOrElse("WEFT_PLANNER_URL", "http://127.0.0.1:8090"),
      sys.env.getOrElse("WEFT_PLANNER_MODEL", "mlx-community/Qwen4-35B-A3B-oQ4e-mtp"))
  private def executor(args: List[String]): Chat = flag(args, "--exec", 2) match
    case Some(List(u, m)) => new Chat(u, m)
    case _ => new Chat(sys.env.getOrElse("WEFT_EXEC_URL", "http://127.0.0.1:8091"),
      sys.env.getOrElse("WEFT_EXEC_MODEL", "mlx-community/Qwen3.5-4B-MLX-4bit"))

  private def problemOf(args: List[String]): String =
    flag(args, "--file").map(f => Files.readString(Path.of(f.head))).getOrElse {
      val p = args.filterNot(_.startsWith("--")).drop(1).headOption.getOrElse("")
      if p == "-" then scala.io.Source.stdin.mkString else p }

  private def runPlan(plan: Plan, problem: String, args: List[String], plannerTokens: Int): Json =
    val limits = flag(args, "--tokens").flatMap(_.head.toIntOption).fold(Planning.limits)(t => Planning.limits.copy(tokens = t))
    val disk = Disk.fresh(); disk.savePlan(plan, problem)
    val st = disk
    val out = run(Planner.handler[Run.P, Pure, Outcome](Planner.fixed)(Store.handler[Run.SP, Run.P, Outcome](st)(
      Exec.handler[Run.App, Run.SP, Outcome](new RemoteExec(executor(args), problem))(Engine.run[Run.App](plan, limits)))))
    Json.obj("run" -> Json.str(disk.dir.getFileName.toString), "ending" -> Json.str(out.ending.toString),
      "answer" -> out.answer.map(a => Render.value(a.value)).getOrElse(Json.Null),
      "tokens" -> Json.obj("planner" -> Json.num(plannerTokens), "executors" -> Json.num(out.spent)),
      "rounds" -> Json.num(out.rounds), "dir" -> Json.str(disk.dir.toString),
      "nodes" -> Json.Arr(plan.nodes.flatMap(n => out.results.get(n.id)).map(r => Render.result(r) match
        case o: Json.Obj => o.without("claims") case j => j).toVector))

  def main(args0: Array[String]): Unit =
    val args = args0.toList
    val out = args match
      case "solve" :: _ =>
        val problem = problemOf(args)
        val (p, pt) = Planning.plan(planner(args), problem)
        p match
          case Right(plan) => runPlan(plan, problem, args, pt)
          case Left(why) => Json.obj("ending" -> Json.str("NoPlan"), "why" -> Json.str(why), "tokens" -> Json.obj("planner" -> Json.num(pt)))
      case "plan" :: _ =>
        val (p, pt) = Planning.plan(planner(args), problemOf(args))
        p match
          case Right(plan) => Json.obj("plan" -> Render.plan(plan), "tokens" -> Json.num(pt))
          case Left(why) => Json.obj("ending" -> Json.str("NoPlan"), "why" -> Json.str(why))
      case "run" :: file :: _ =>
        val problem = flag(args, "--problem").map(_.head).getOrElse("")
        PlanJson.parse(Files.readString(Path.of(file))) match
          case Left(why) => Json.obj("ending" -> Json.str("BadPlan"), "why" -> Json.str(why))
          case Right(plan) =>
            val v = plan.check(Planning.limits)
            if v.nonEmpty then Json.obj("ending" -> Json.str("Rejected"), "why" -> Json.str(v.mkString("; ")))
            else runPlan(plan, problem, args, 0)
      case "show" :: run :: rest =>
        val d = Disk.root.resolve(run)
        rest.headOption.filterNot(_.startsWith("--")) match
          case Some(node) =>
            val t = d.resolve("nodes").resolve(node.replaceAll("[^A-Za-z0-9_.-]", "_") + ".trace")
            Json.obj("run" -> Json.str(run), "node" -> Json.str(node), "trace" -> Json.str(if Files.exists(t) then Files.readString(t) else "(no such node)"))
          case None =>
            val nodes = if Files.isDirectory(d.resolve("nodes")) then Files.list(d.resolve("nodes")).toArray.map(_.toString).filter(_.endsWith(".json")).sorted.toVector else Vector.empty
            Json.obj("run" -> Json.str(run), "plan" -> Json.fromText(Files.readString(d.resolve("plan.json"))),
              "results" -> Json.Arr(nodes.map(f => Json.fromText(Files.readString(Path.of(f))))))
      case "runs" :: _ =>
        val rs = if Files.isDirectory(Disk.root) then Files.list(Disk.root).toArray.map(_.toString).sorted.reverse.take(30).map(p => Path.of(p).getFileName.toString) else Array.empty[String]
        Json.obj("runs" -> Json.Arr(rs.toVector.map(Json.str)))
      case _ =>
        Json.obj("usage" -> Json.str("weft graph solve|plan|run|show|runs; see the SPEC §17"))
    println(Json.pretty(out))
