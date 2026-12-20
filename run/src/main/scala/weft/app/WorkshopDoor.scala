package weft.app

import okay.effects.json.Json
import okay.effects.machine.Machine
import okay.effects.{Sum, Void}
import okay.mcp.{Link, Servers, ToolCall, ToolResult, ToolSpec}

/** THE WORKSHOP'S DOOR (`weft workshop mcp`, stdio): an agent develops a model without being able to break the one that runs.
 * It checks, stores, runs and compares drafts (data: see `Draft`), asks for a promotion, and rolls back. What it cannot do, by
 * construction: approve (only the owner, on the command line: `weft workshop approve`), choose the policy (the owner's
 * environment: WEFT_WORKSHOP_OWNERS), or touch a model that is not a draft. Every call by this door is logged as `agent`. */
object WorkshopDoor:
  val servers = Servers()(Machine)
  import Machine.*
  type L[X] = Sum[Void, Link, X]

  val by = WorkshopTools.by
  def policy: Workshop.Policy = WorkshopTools.policy
  def shop: Workshop = WorkshopTools.shop
  val info: String = WorkshopTools.info

  val specs: List[ToolSpec] = WorkshopTools.specs.toList.map(t => ToolSpec(t.name, t.description, t.schema))

  def answer(w: Workshop, c: ToolCall, launch: (Seq[String], Long) => Sandbox.Outcome = WorkshopTools.sandbox): ToolResult =
    val (text, bad) = WorkshopTools.call(w, c.name, c.arguments, launch)
    if bad then ToolResult.error(text) else ToolResult.text(text)

  val tools: servers.Tools[L] = new servers.Tools[L]:
    def list: List[ToolSpec] ! L = pure(specs)
    def call(c: ToolCall): ToolResult ! L = pure(answer(shop, c))

  def serve(): Unit =
    val server = servers.Server[L]("weft-workshop", "0.1.0", tools, instructions = Some(
      "Develop a model in a draft, check it, run and compare it in a sandbox, then ask for a promotion; read workshop_info first. " +
        "The live model never changes except through the owner's gate."))
    Machine.run(servers.links.stdio(servers.serve[L](server)))

  /** `weft workshop ...` for the owner: mcp | aliases | log | approve <version> [why] | rollback <alias> [why] */
  def main(args: Array[String]): Unit = args.toList match
    case "mcp" :: _ => serve()
    case "aliases" :: _ => println(Json.pretty(Json.obj(shop.aliases.toSeq.sortBy(_._1).map((k, v) => k -> Json.str(v))*)))
    case "log" :: _ => shop.log.foreach(e => println(e.render))
    case "approve" :: v :: why =>
      val who = sys.env.get("WEFT_WORKSHOP_OWNER").getOrElse("owner")
      shop.approve(v, who, why.mkString(" ")).fold(m => { System.err.println(m); sys.exit(1) }, _ => println(s"approved $v as $who"))
    case "rollback" :: name :: why =>
      val who = sys.env.get("WEFT_WORKSHOP_OWNER").getOrElse("owner")
      shop.rollback(name, who, why.mkString(" ")).fold(m => { System.err.println(m); sys.exit(1) }, v => println(s"$name -> $v"))
    case "gc" :: rest =>
      val hours = rest.sliding(2).collectFirst { case List("--hours", n) => n.toLong }.getOrElse(24L)
      val gone = Draft.collect(shop, hours, dry = rest.contains("--dry"))
      println((if rest.contains("--dry") then "would remove" else "removed") + s" ${gone.size}: ${gone.mkString(" ")}")
    case _ => System.err.println("usage: weft workshop mcp | aliases | log | approve <version> [why] | rollback <alias> [why] | gc [--hours N] [--dry]"); sys.exit(2)
