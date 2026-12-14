package weft.graph

import okay.effects.json.Json

/** THE PLAN IN JSON: what an orchestrator model writes. {"nodes": [{"id", "kind", "goal", "deps", "schema", "how", "budget"}]};
 * `kind` assume|derive|check|merge|answer; `schema` number|text|choice:a,b (or {"type", "unit", "options"}); `how` model|
 * calc|vote|pick (calc: the goal is an expression, `$id` for a dependency's value; vote: the dependencies' values agree
 * by majority, else the median; pick: the last dependency's value). Text around the object is ignored. */
object PlanJson:
  /** a reply as a plan; a malformed one is tried once more with its trailing commas removed (a small model's usual
   * slip), the first error kept when that does not help */
  def parse(text: String, executorBudget: Int = 800): Either[String, Plan] =
    read(text, executorBudget) match
      case ok @ Right(_) => ok
      case Left(why) =>
        val fixed = text.replaceAll(""",(\s*[\]}])""", "$1")
        if fixed == text then Left(why) else read(fixed, executorBudget).left.map(_ => why)

  private def read(text: String, executorBudget: Int): Either[String, Plan] =
    try
      val from = text.indexOf('{'); val to = text.lastIndexOf('}')
      if from < 0 || to < from then Left("no JSON object in the reply")
      else
        val j = Json.fromText(text.substring(from, to + 1))
        val nodes = j("nodes").list.map { n =>
          val id = Id(n("id").string)
          val kind = n("kind").string.toLowerCase match
            case "assume" => Kind.Assume
            case "derive" => Kind.Derive
            case "check" => Kind.Check
            case "merge" => Kind.Merge
            case "answer" => Kind.Answer
            case k => throw new IllegalArgumentException(s"unknown kind `$k`")
          val deps = n.field("deps").map(_.list.map(d => Id(d.string)).toList).getOrElse(Nil)
          val how = n.field("how").map(_.string.toLowerCase).getOrElse("model") match
            case "model" => How.Model("executor")
            case "orchestrator" => How.Model("orchestrator")
            case t if Exact.standard(t).isDefined => How.Tool(t)
            case h @ ("vote" | "pick" | "route") => How.Code(h)
            case h => throw new IllegalArgumentException(s"unknown how `$h`")
          val schema = n.field("schema") match
            case None => Schema.Text
            case Some(Json.Str(s)) => schemaOf(s, "", Nil)
            case Some(o) => schemaOf(o("type").string, o.field("unit").map(_.string).getOrElse(""),
              o.field("options").map(_.list.map(_.string).toList).getOrElse(Nil))
          val budget = n.field("budget").map(_.int).getOrElse(if how == How.Model("executor") || how.isInstanceOf[How.Tool] && how != How.Tool("calc") then executorBudget else 0)
          Node(id, kind, n.field("goal").map(_.string).getOrElse(""), deps, schema, budget, how)
        }
        Right(Plan(nodes))
    catch case e: Exception => Left(e.getMessage)

  private def schemaOf(t: String, unit: String, options: List[String]): Schema =
    t.toLowerCase.split(":", 2).toList match
      case "number" :: _ => Schema.Number(unit)
      case "text" :: _ => Schema.Text
      case "choice" :: rest => Schema.Choice(if options.nonEmpty then options else rest.flatMap(_.split(",")).map(_.trim).toList)
      case _ => throw new IllegalArgumentException(s"unknown schema `$t`")

object Render:
  import okay.effects.json.Json.*
  private def schema(s: Schema): Json = s match
    case Schema.Number(u) => obj("type" -> str("number"), "unit" -> str(u))
    case Schema.Choice(os) => obj("type" -> str("choice"), "options" -> Arr(os.map(str).toVector))
    case Schema.Text => obj("type" -> str("text"))
  private def how(h: How): String = h match
    case How.Model(r) => if r == "orchestrator" then "orchestrator" else "model"
    case How.Tool(t) => t
    case How.Code(c) => c
  def value(v: Value): Json = v match
    case Value.Num(x) => num(x)
    case Value.Rat(n, d) => str(s"$n/$d")
    case Value.Str(s) => str(s)
    case Value.Absent => Null
  def plan(p: Plan): Json = obj("nodes" -> Arr(p.nodes.map(n => obj("id" -> str(n.id.value), "kind" -> str(n.kind.toString.toLowerCase),
    "goal" -> str(n.goal), "deps" -> Arr(n.deps.map(d => str(d.value)).toVector), "schema" -> schema(n.schema),
    "how" -> str(how(n.how)), "budget" -> num(n.budget)))))
  /** a result without its trace (the trace is a file of its own) */
  def result(r: Result): Obj = obj("id" -> str(r.id.value), "status" -> str(r.status.toString), "value" -> value(r.value),
    "claims" -> Arr(r.claims.map(c => obj("text" -> str(c.text), "rests" -> Arr(c.rests.map(i => str(i.value)).toVector))).toVector),
    "tokens" -> num(r.tokens))
