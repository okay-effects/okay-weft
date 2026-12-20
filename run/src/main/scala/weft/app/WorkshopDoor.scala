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

  val by = "agent"

  def policy: Workshop.Policy =
    new Workshop.Standard(sys.env.get("WEFT_WORKSHOP_OWNERS").map(_.split(',').map(_.trim).filter(_.nonEmpty).toSet).getOrElse(Set("owner")))

  def shop: Workshop = new Workshop(Workshop.root, policy, Draft.keep)

  private def string(name: String, about: String) = name -> Json.obj("type" -> Json.Str("string"), "description" -> Json.Str(about))
  private def integer(name: String, about: String) = name -> Json.obj("type" -> Json.Str("integer"), "description" -> Json.Str(about))
  private def schema(required: Vector[String], props: (String, Json)*) =
    Json.obj("type" -> Json.Str("object"), "properties" -> Json.obj(props*), "required" -> Json.Arr(required.map(Json.Str(_))))

  val info: String =
    """The Workshop: change a model without being able to break the one that runs.
      |A DRAFT is the recipe of a model, JSON text:
      |  {"kind":"derive","from":"<repo>","layers":"pairs"}                      layers of the source applied as the spec says
      |  {"kind":"patch","from":"<repo>","patch":{"add_eos":[3]},"template":"..."}  the model's program as data (eos, logit_scale, layer_scale)
      |  {"kind":"program","from":"<repo>","source":"class X(config: String) extends weft.models.LmFamily ..."}  code: an owner must approve it
      |Steps: workshop_check (says what is wrong, makes nothing) -> workshop_commit (a VERSION: its id is its content, never changes)
      |-> workshop_run (one question to the draft, in a process with a time and memory budget) -> workshop_compare (the draft and a
      |reference model on a suite: {"cases":[{"prompt","expect"}]}; the numbers are kept) -> workshop_promote (an alias such as `live`
      |moves to the version, if the owner's gate lets it: a no-worse compare, and an owner's approval for a program) -> workshop_rollback.
      |Any alias other than the protected ones (`live`) is free: keep drafts under names like `try-1`. The log (workshop_log) is append-only.""".stripMargin

  val specs: List[ToolSpec] = List(
    ToolSpec("workshop_info", "How the Workshop works: drafts, versions, aliases, the gate. Read once before the rest.", schema(Vector.empty)),
    ToolSpec("workshop_check", "What is wrong with a draft (JSON text), in words; makes nothing, touches no model.",
      schema(Vector("draft"), string("draft", "the draft, JSON"))),
    ToolSpec("workshop_commit", "Store a draft as a version (its id is the content's hash). Refused when it does not check. `parent` is the version it was made from.",
      schema(Vector("draft"), string("draft", "the draft, JSON"), string("parent", "the version it was made from, if any"), string("note", "why"))),
    ToolSpec("workshop_run", "Ask a version one question in its own process (time and heap budget); returns how it ended and what it said.",
      schema(Vector("version", "prompt"), string("version", "a version id"), string("prompt", "the question"),
        integer("seconds", "the time budget (default 120)"), integer("tokens", "the reply budget (default 128)"))),
    ToolSpec("workshop_compare", "A version against a reference model on a suite: passes, regressions, gains, noWorse. The numbers go to the log; the gate reads them.",
      schema(Vector("version", "reference", "suite"), string("version", "a version id"), string("reference", "the model to compare with, e.g. a repo name"),
        string("suite", "{\"cases\":[{\"prompt\":\"..\",\"expect\":\"..\"}]}"), integer("seconds", "the time budget per question (default 120)"))),
    ToolSpec("workshop_promote", "Point an alias at a version. The owner's gate may refuse, and says why; nothing changes then.",
      schema(Vector("version", "alias"), string("version", "a version id"), string("alias", "the alias, e.g. live or try-1"), string("why", "why"))),
    ToolSpec("workshop_rollback", "An alias back to the version it had before its last move.",
      schema(Vector("alias"), string("alias", "the alias"), string("why", "why"))),
    ToolSpec("workshop_aliases", "Every alias and the version it points at.", schema(Vector.empty)),
    ToolSpec("workshop_log", "The append-only log, the newest last.", schema(Vector.empty, integer("limit", "how many of the newest (default 50)"))))

  private def arg(c: ToolCall, k: String): Option[String] = c.arguments match
    case o: Json.Obj => o.get(k).collect { case Json.Str(s) => s; case Json.Num(n) => n.toString }
    case _ => None
  private def int(c: ToolCall, k: String): Option[Int] = arg(c, k).flatMap(_.toDoubleOption).map(_.toInt)

  private def said[A](r: Either[String, A])(f: A => ToolResult): ToolResult = r.fold(ToolResult.error, f)

  def answer(w: Workshop, c: ToolCall, launch: (Seq[String], Long) => Sandbox.Outcome = (cmd, ms) => Sandbox.run(cmd, ms)): ToolResult =
    def need(k: String) = arg(c, k).getOrElse(sys.error(s"$k is required"))
    try c.name match
      case "workshop_info" => ToolResult.text(info)
      case "workshop_check" =>
        val r = Draft.check(need("draft"))
        ToolResult.text(Json.pretty(Json.obj("ok" -> Json.bool(r.ok), "errors" -> Json.Arr(r.errors.map(Json.Str(_)).toVector))))
      case "workshop_commit" =>
        val draft = need("draft"); val r = Draft.check(draft)
        if !r.ok then ToolResult.error(r.errors.mkString("; "))
        else said(w.commit(draft, arg(c, "parent").filter(_.nonEmpty), by, arg(c, "note").getOrElse("")))(id =>
          ToolResult.text(Json.pretty(Json.obj("version" -> Json.str(id)))))
      case "workshop_run" =>
        val v = need("version")
        said(w.read(v).toRight(s"unknown version `$v`")) { text =>
          val b = Draft.Budget(int(c, "seconds").getOrElse(120), 2048, int(c, "tokens").getOrElse(128))
          said(Draft.run(text, v, need("prompt"), b, launch))(o =>
            ToolResult.text(Json.pretty(Json.obj("ending" -> Json.str(o.ending.toString), "millis" -> Json.num(o.millis),
              "output" -> Json.str(o.output), "cut" -> Json.bool(o.cut))))) }
      case "workshop_compare" =>
        val v = need("version")
        said(w.read(v).toRight(s"unknown version `$v`")) { text =>
          val b = Draft.Budget(int(c, "seconds").getOrElse(120))
          said(Compare.compare(text, v, need("reference"), need("suite"), b, launch)) { d =>
            val j = d.toJson
            w.report(v, by, d.noWorse, Json.pretty(j))
            ToolResult.text(Json.pretty(j)) } }
      case "workshop_promote" =>
        said(w.point(need("alias"), need("version"), by, arg(c, "why").getOrElse("")))(_ =>
          ToolResult.text(Json.pretty(Json.obj("alias" -> Json.str(need("alias")), "version" -> Json.str(need("version"))))))
      case "workshop_rollback" =>
        said(w.rollback(need("alias"), by, arg(c, "why").getOrElse("")))(v =>
          ToolResult.text(Json.pretty(Json.obj("alias" -> Json.str(need("alias")), "version" -> Json.str(v)))))
      case "workshop_aliases" =>
        ToolResult.text(Json.pretty(Json.obj(w.aliases.toSeq.sortBy(_._1).map((k, v) => k -> Json.str(v))*)))
      case "workshop_log" =>
        ToolResult.text(Json.pretty(Json.Arr(w.log.takeRight(int(c, "limit").getOrElse(50)))))
      case other => ToolResult.error(s"no tool $other")
    catch case e: Exception => ToolResult.error(Option(e.getMessage).getOrElse(e.toString))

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
