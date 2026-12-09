package weft.graph

import okay.effects.json.Json

import java.nio.file.{Files, Path}

/** `weft graph`: the inference graph from the command line (SPEC §17). JSON on stdout, so an agent (a skill, an MCP door) reads it.
 *   weft graph solve "<problem>" | solve --file f | solve -          plan it with the planner model, run it
 *   weft graph plan "<problem>"                                      the plan only
 *   weft graph run <plan.json> --problem "<problem>"                 run a plan written elsewhere (by an agent)
 *   weft graph show <run> [node]                                     a run's state and result, or one node's whole trace
 *   weft graph runs                                                  the runs kept
 *   weft graph mcp                                                   (bin/weft) the same operations as MCP tools over stdio
 * flags: --planner URL MODEL (default WEFT_PLANNER_URL / WEFT_PLANNER_MODEL, else okay-mlx :8090), --exec URL MODEL (WEFT_EXEC_URL /
 * WEFT_EXEC_MODEL, else :8091 and Qwen3.5-4B), --tokens N (the plan's budget, 40000) */
object Cli:
  private def flag(args: List[String], name: String, n: Int = 1): Option[List[String]] =
    val i = args.indexOf(name); if i >= 0 && i + n < args.size + 1 then Some(args.slice(i + 1, i + 1 + n)) else None

  private def models(args: List[String]): Ops.Models =
    Ops.defaults(flag(args, "--planner", 2).map(l => (l(0), l(1))), flag(args, "--exec", 2).map(l => (l(0), l(1))))
  private def tokens(args: List[String]): Option[Int] = flag(args, "--tokens").flatMap(_.head.toIntOption)

  private def problemOf(args: List[String]): String =
    flag(args, "--file").map(f => Files.readString(Path.of(f.head))).getOrElse {
      val p = args.filterNot(_.startsWith("--")).drop(1).headOption.getOrElse("")
      if p == "-" then scala.io.Source.stdin.mkString else p }

  def main(args0: Array[String]): Unit =
    val args = args0.toList
    val out = args match
      case "solve" :: _ => val (d, t) = Ops.start(Ops.solve(problemOf(args), models(args), tokens(args), _)); t.join(); Ops.state(d.dir.getFileName.toString)("result")
      case "plan" :: _ => Ops.plan(problemOf(args), models(args))
      case "run" :: file :: _ =>
        Ops.parse(Files.readString(Path.of(file))) match
          case Left(e) => e
          case Right(plan) =>
            val problem = flag(args, "--problem").map(_.head).getOrElse("")
            val (d, t) = Ops.start(Ops.execute(plan, problem, models(args), tokens(args), _, 0)); t.join()
            Ops.state(d.dir.getFileName.toString)("result")
      case "show" :: run :: rest =>
        rest.headOption.filterNot(_.startsWith("--")).fold(Ops.state(run))(Ops.trace(run, _))
      case "runs" :: _ => Ops.runs()
      case _ => Json.obj("usage" -> Json.str("weft graph solve|plan|run|show|runs; see the SPEC §17"))
    if out != Json.Null then println(Json.pretty(out))
