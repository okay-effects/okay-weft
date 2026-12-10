package weft.graph

/** THE INFERENCE GRAPH AS DATA (SPEC §17): a plan is a value — a DAG of nodes — not text and not a coroutine. */
final case class Id(value: String):
  override def toString: String = value

enum Kind:
  case Assume, Derive, Check, Merge, Answer

enum Status:
  case Proved, Refuted, Open, Failed

/** what a node's value must look like: a form, not free text where a form is possible */
enum Schema:
  case Number(unit: String)
  case Choice(options: List[String])
  case Text

  def accepts(v: Value): Boolean = (this, v) match
    case (Number(_), Value.Num(x)) => !x.isNaN && !x.isInfinite
    case (Choice(os), Value.Str(s)) => os.exists(_.equalsIgnoreCase(s.trim))
    case (Text, Value.Str(s)) => s.trim.nonEmpty
    case _ => false

  /** the value as this schema wants it, when it can be: a number written as text ("8", "3.2") becomes a number (a
   * small model's step often answers a text node with a number, and the next node needs it as one) */
  def coerce(v: Value): Value = (this, v) match
    case (Number(_), Value.Str(s)) =>
      s.trim.replace(",", "").toDoubleOption.fold(v)(Value.Num(_))
    case _ => v

enum Value:
  case Num(v: Double)
  case Str(s: String)
  case Absent

/** how a node is done: a model in a role (a small context), an exact tool (no model), or a function over the results */
enum How:
  case Model(role: String)
  case Tool(name: String)
  case Code(name: String)

final case class Node(id: Id, kind: Kind, goal: String, deps: List[Id], schema: Schema, budget: Int, how: How)

/** what a node asserts, and the nodes it rests on */
final case class Claim(text: String, rests: List[Id])

/** a node's outcome: the status, the value (by the node's schema), its claims, the tokens spent, and where its whole
 * reasoning is kept (the graph carries the result only) */
final case class Result(id: Id, status: Status, value: Value, claims: List[Claim], tokens: Int, trace: String)

/** what a plan must keep to within, whoever wrote it */
final case class Limits(tokens: Int = 100000, rounds: Int = 8, minLevels: Int = 1, retries: Int = 1,
    orchestrator: String = "orchestrator")

enum Violation:
  case Duplicate(id: Id)
  case Unknown(node: Id, dep: Id)
  case Cycle
  case OverBudget(total: Int, cap: Int)
  case OrchestratorAnswers(node: Id)
  case TooFewLevels(have: Int, need: Int)
  case NoAnswer
  case BadExpression(node: Id, why: String)

/** a DAG of nodes */
final case class Plan(nodes: Vector[Node]):
  def byId: Map[Id, Node] = nodes.map(n => n.id -> n).toMap

  /** the nodes in layers: a layer's dependencies are all in earlier layers (a cycle or an unknown dependency leaves nodes out) */
  def levels: Vector[Vector[Node]] =
    var done = Set.empty[Id]; var rest = nodes; val out = Vector.newBuilder[Vector[Node]]
    var go = true
    while go && rest.nonEmpty do
      val (ready, later) = rest.partition(_.deps.forall(done))
      if ready.isEmpty then go = false
      else { out += ready; done ++= ready.map(_.id); rest = later }
    out.result()

  /** the rules of §17.4: what the engine refuses, whoever wrote the plan */
  def check(limits: Limits): List[Violation] =
    val dup = nodes.groupBy(_.id).collect { case (id, ns) if ns.size > 1 => Violation.Duplicate(id) }.toList
    val unknown = nodes.flatMap(n => n.deps.filterNot(byId.contains).map(d => Violation.Unknown(n.id, d))).toList
    val cyclic = if unknown.isEmpty && dup.isEmpty && levels.map(_.size).sum < nodes.size then List(Violation.Cycle) else Nil
    val total = nodes.map(_.budget).sum
    val over = if total > limits.tokens then List(Violation.OverBudget(total, limits.tokens)) else Nil
    val answers = nodes.filter(_.kind == Kind.Answer)
    val selfAnswer = answers.collect { case n if n.how == How.Model(limits.orchestrator) => Violation.OrchestratorAnswers(n.id) }.toList
    val none = if answers.isEmpty then List(Violation.NoAnswer) else Nil
    val shallow = if cyclic.isEmpty && unknown.isEmpty && levels.size < limits.minLevels
      then List(Violation.TooFewLevels(levels.size, limits.minLevels)) else Nil
    // a calc node is an expression over its dependencies: parsed now, so a plan that cannot run is refused before it does
    val exprs = nodes.flatMap { n => n.how match
      case How.Tool(name) if Exact.standard(name).exists(_.language.writing == Writing.Direct) =>
        Exact.standard.check(name, n.goal, n.deps.map(_.value).toSet).left.toOption.map(r => Violation.BadExpression(n.id, r.message))
      case _ => None }
    dup ++ unknown ++ cyclic ++ over ++ selfAnswer ++ none ++ shallow ++ exprs
