package weft.app

import okay.effects.json.Json

/** THE WORKSHOP'S TOOLS, with no transport in them: a name, arguments as JSON, a text and whether it is an error. Two doors
 * stand on them: `weft workshop mcp` (`WorkshopDoor`, stdio, okay-mcp) and the okay-mlx gateway's `/mcp`. What an agent may
 * do is only here: it checks, stores, runs and compares drafts, asks for a promotion and rolls back; it cannot approve (no tool
 * for it) and cannot choose the policy (the owner's environment). Every call is logged as `agent`. */
object WorkshopTools:
  val by = "agent"

  final case class Spec(name: String, description: String, required: Vector[String], props: Vector[(String, String, String)]):
    /** the JSON Schema of the arguments */
    def schema: Json =
      Json.obj("type" -> Json.Str("object"),
        "properties" -> Json.obj(props.map((n, t, d) => n -> Json.obj("type" -> Json.Str(t), "description" -> Json.Str(d)))*),
        "required" -> Json.Arr(required.map(Json.Str(_))))

  private def str(n: String, d: String) = (n, "string", d)
  private def int(n: String, d: String) = (n, "integer", d)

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
      |Any alias other than the protected ones (`live`) is free: keep drafts under names like `try-1`. The log (workshop_log) is append-only.
      |On the okay-mlx gateway a promoted alias is a model name: weft/@<alias> (a session keeps the version it began with).""".stripMargin

  val specs: Vector[Spec] = Vector(
    Spec("workshop_info", "How the Workshop works: drafts, versions, aliases, the gate. Read once before the rest.", Vector.empty, Vector.empty),
    Spec("workshop_check", "What is wrong with a draft (JSON text), in words; makes nothing, touches no model.",
      Vector("draft"), Vector(str("draft", "the draft, JSON"))),
    Spec("workshop_commit", "Store a draft as a version (its id is the content's hash). Refused when it does not check. `parent` is the version it was made from.",
      Vector("draft"), Vector(str("draft", "the draft, JSON"), str("parent", "the version it was made from, if any"), str("note", "why"))),
    Spec("workshop_run", "Ask a version one question in its own process (time and heap budget); returns how it ended and what it said.",
      Vector("version", "prompt"), Vector(str("version", "a version id"), str("prompt", "the question"),
        int("seconds", "the time budget (default 120)"), int("tokens", "the reply budget (default 128)"))),
    Spec("workshop_compare", "A version against a reference model on a suite: passes, regressions, gains, noWorse. The numbers go to the log; the gate reads them.",
      Vector("version", "reference", "suite"), Vector(str("version", "a version id"), str("reference", "the model to compare with, e.g. a repo name"),
        str("suite", "{\"cases\":[{\"prompt\":\"..\",\"expect\":\"..\"}]}"), int("seconds", "the time budget per question (default 120)"))),
    Spec("workshop_promote", "Point an alias at a version. The owner's gate may refuse, and says why; nothing changes then.",
      Vector("version", "alias"), Vector(str("version", "a version id"), str("alias", "the alias, e.g. live or try-1"), str("why", "why"))),
    Spec("workshop_rollback", "An alias back to the version it had before its last move.",
      Vector("alias"), Vector(str("alias", "the alias"), str("why", "why"))),
    Spec("workshop_aliases", "Every alias and the version it points at.", Vector.empty, Vector.empty),
    Spec("workshop_log", "The append-only log, the newest last.", Vector.empty, Vector(int("limit", "how many of the newest (default 50)"))))

  def policy: Workshop.Policy =
    new Workshop.Standard(sys.env.get("WEFT_WORKSHOP_OWNERS").map(_.split(',').map(_.trim).filter(_.nonEmpty).toSet).getOrElse(Set("owner")))

  /** the owner's workshop: its directory, its policy, and the making of a promoted version's model */
  def shop: Workshop = new Workshop(Workshop.root, policy, Draft.keep)

  private def arg(args: Json, k: String): Option[String] = args match
    case o: Json.Obj => o.get(k).collect { case Json.Str(s) => s; case Json.Num(n) => n.toString }
    case _ => None
  private def number(args: Json, k: String): Option[Int] = arg(args, k).flatMap(_.toDoubleOption).map(_.toInt)

  private def said[A](r: Either[String, A])(f: A => (String, Boolean)): (String, Boolean) = r.fold((_, true), f)
  private def ok(j: Json): (String, Boolean) = (Json.pretty(j), false)

  type Launch = (Seq[String], Long) => Sandbox.Outcome
  val sandbox: Launch = (cmd, ms) => Sandbox.run(cmd, ms)

  /** (text, is it an error) */
  def call(w: Workshop, name: String, args: Json, launch: Launch = sandbox): (String, Boolean) =
    def need(k: String) = arg(args, k).getOrElse(sys.error(s"$k is required"))
    try name match
      case "workshop_info" => (info, false)
      case "workshop_check" =>
        val r = Draft.check(need("draft"))
        ok(Json.obj("ok" -> Json.bool(r.ok), "errors" -> Json.Arr(r.errors.map(Json.Str(_)).toVector)))
      case "workshop_commit" =>
        val draft = need("draft"); val r = Draft.check(draft)
        if !r.ok then (r.errors.mkString("; "), true)
        else said(w.commit(draft, arg(args, "parent").filter(_.nonEmpty), by, arg(args, "note").getOrElse("")))(id =>
          ok(Json.obj("version" -> Json.str(id))))
      case "workshop_run" =>
        val v = need("version")
        said(w.read(v).toRight(s"unknown version `$v`")) { text =>
          val b = Draft.Budget(number(args, "seconds").getOrElse(120), 2048, number(args, "tokens").getOrElse(128))
          said(Draft.run(text, v, need("prompt"), b, launch))(o =>
            ok(Json.obj("ending" -> Json.str(o.ending.toString), "millis" -> Json.num(o.millis),
              "output" -> Json.str(o.output), "cut" -> Json.bool(o.cut)))) }
      case "workshop_compare" =>
        val v = need("version")
        said(w.read(v).toRight(s"unknown version `$v`")) { text =>
          val b = Draft.Budget(number(args, "seconds").getOrElse(120))
          said(Compare.compare(text, v, need("reference"), need("suite"), b, launch)) { d =>
            val j = d.toJson
            w.report(v, by, d.noWorse, Json.pretty(j))
            ok(j) } }
      case "workshop_promote" =>
        said(w.point(need("alias"), need("version"), by, arg(args, "why").getOrElse("")))(_ =>
          ok(Json.obj("alias" -> Json.str(need("alias")), "version" -> Json.str(need("version")))))
      case "workshop_rollback" =>
        said(w.rollback(need("alias"), by, arg(args, "why").getOrElse("")))(v =>
          ok(Json.obj("alias" -> Json.str(need("alias")), "version" -> Json.str(v))))
      case "workshop_aliases" =>
        ok(Json.obj(w.aliases.toSeq.sortBy(_._1).map((k, v) => k -> Json.str(v))*))
      case "workshop_log" => ok(Json.Arr(w.log.takeRight(number(args, "limit").getOrElse(50))))
      case other => (s"no tool $other", true)
    catch case e: Exception => (Option(e.getMessage).getOrElse(e.toString), true)
