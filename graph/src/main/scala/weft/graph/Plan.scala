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
    case (Number(_), Value.Rat(_, _)) => true
    case (Choice(os), Value.Str(s)) => os.exists(_.equalsIgnoreCase(s.trim))
    case (Text, Value.Str(s)) => s.trim.nonEmpty
    case _ => false

  /** the value as this schema wants it, when it can be: a number written as text ("8", "3.2") becomes a number (a
   * small model's step often answers a text node with a number, and the next node needs it as one) */
  def coerce(v: Value): Value = (this, v) match
    case (Number(_), Value.Str(s)) =>
      s.trim.replace(",", "").toDoubleOption.fold(v)(Value.Num(_))
    case _ => v

/** A NODE'S VALUE. A number is a `Num` (a double) when that is the number exactly — an integer up to 2^53, a dyadic
 * fraction, or a decimal an inexact step (sin, a model's reading) gave — and a `Rat` (an exact fraction, any size)
 * when a double would lose it: 1/3, 0.1 from exact arithmetic, 2^100. So a value crosses nodes and subsystems without
 * rounding, and `Datum`s and values convert both ways with nothing lost. */
enum Value:
  case Num(v: Double)
  case Rat(n: BigInt, d: BigInt)
  case Str(s: String)
  case Absent

object Value:
  private val limit = BigInt(1) << 53
  /** an exact fraction (lowest terms, d > 0) as a value: a double where that is exact, else a `Rat` */
  def exact(n: BigInt, d: BigInt): Value =
    if d == 1 && n.abs <= limit then Num(n.toDouble)
    else if d > 1 && (d & (d - 1)) == 0 && n.abs <= limit then Num(n.toDouble / d.toDouble)
    else Rat(n, d)

  def of(d: Datum): Value = d match
    case Datum.Int(v) => exact(v, 1)
    case Datum.Num(v) => Num(v)
    case Datum.Rat(n, dd) => exact(n, dd)
    case Datum.Bool(b) => Num(if b then 1 else 0)
    case Datum.Str(s) => Str(s)
    case _ => Absent

  def datum(v: Value): Datum = v match
    case Num(x) => if x == x.toLong && math.abs(x) < 1e15 then Datum.Int(BigInt(x.toLong)) else Datum.Num(x)
    case Rat(n, d) => Datum.Rat(n, d)
    case Str(s) => Datum.Str(s)
    case Absent => Datum.Nothing

  def number(v: Value): Option[Double] = v match
    case Num(x) => Some(x)
    case Rat(n, d) => Some(BigDecimal(n).bigDecimal.divide(BigDecimal(d).bigDecimal, java.math.MathContext.DECIMAL64).doubleValue)
    case _ => None

  /** as a person reads it: an integer whole, a decimal to 15 significant digits, a word as it is */
  def text(v: Value): String = v match
    case Num(x) => if x == x.toLong && math.abs(x) < 1e15 then x.toLong.toString else x.toString
    case Rat(n, d) =>
      if d == 1 then n.toString
      else BigDecimal(n).bigDecimal.divide(BigDecimal(d).bigDecimal, new java.math.MathContext(15)).stripTrailingZeros.toPlainString
    case Str(s) => s
    case Absent => ""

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

/** what a plan must keep to within, whoever wrote it. `maxNodes` caps the plan's size when a caller sets it; `proof`:
 * the answer must rest on a check or a vote (the plan as a proof, not a chain of model steps ending in a pick) - the
 * orchestrator asks it, a fallback chain of thought need not */
final case class Limits(tokens: Int = 100000, rounds: Int = 8, minLevels: Int = 1, retries: Int = 1,
    orchestrator: String = "orchestrator", maxNodes: Option[Int] = None, proof: Boolean = false)

enum Violation:
  case Duplicate(id: Id)
  case Unknown(node: Id, dep: Id)
  case Cycle
  case OverBudget(total: Int, cap: Int)
  case OrchestratorAnswers(node: Id)
  case TooFewLevels(have: Int, need: Int)
  case NoAnswer
  case BadExpression(node: Id, why: String)
  case AnswerKind(want: String, got: String)
  case TooManyNodes(have: Int, cap: Int)
  case NoGoal(node: Id)
  case NotSelfContained(node: Id)
  case WeakVote(node: Id, deps: Int)
  case DependentVote(node: Id, first: Id, second: Id)
  /** the answer `node` rests on no check and no vote: `on` are the steps it takes its value from, none of them a
   * proof */
  case UnprovedAnswer(node: Id, on: List[Id])
  /** a node reads a choice's symbol as a number (a calc using it, a pick or a vote into a number schema) and no option
   * is a number */
  case ChoiceNotNumber(reader: Id, node: Id, options: List[String])
  /** a route is not a symbol of its reader among the nodes it depends on: `why` says which */
  case BadRoute(node: Id, why: String)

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

  /** what `id` rests on through its dependencies, not itself (a cycle cannot run away with it) */
  def rests(id: Id): Set[Id] =
    val seen = scala.collection.mutable.Set.empty[Id]
    var todo = byId.get(id).toList.flatMap(_.deps)
    while todo.nonEmpty do
      val d = todo.head; todo = todo.tail
      if seen.add(d) then todo = byId.get(d).toList.flatMap(_.deps) ++ todo
    seen.toSet

  /** a node that justifies a value: a check (a claim verified) or a vote (routes that agree). The answer itself counts
   * when it is a vote - its agreement is the proof. */
  private def proof(n: Node): Boolean = n.kind == Kind.Check || n.how == How.Code("vote")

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
    // THE PLAN AS A PROOF: an answer rests on a check or a vote somewhere in what it is made of, not only on
    // model steps
    val proofs = nodes.filter(proof).map(_.id).toSet
    val unproved =
      if !limits.proof || dup.nonEmpty || unknown.nonEmpty || cyclic.nonEmpty then Nil
      else answers.filter(n => !proofs.contains(n.id) && rests(n.id).intersect(proofs).isEmpty)
        .map(n => Violation.UnprovedAnswer(n.id, n.deps))
    // a calc node is an expression over its dependencies: parsed now, so a plan that cannot run is refused before it does
    val exprs = nodes.flatMap { n => n.how match
      case How.Tool(name) if Exact.standard(name).exists(!_.language.writing.isInstanceOf[Writing.Written]) =>
        Exact.standard.check(name, n.goal, n.deps.map(_.value).toSet).left.toOption.map(r => Violation.BadExpression(n.id, r.message))
      case _ => None }
    // COARSER PLANS: the cap when the limits set one, a goal that says what it does, and a model's (or prog's)
    // step that carries its own words rather than only pointing at its dependencies
    val many = limits.maxNodes.filter(nodes.size > _).map(cap => Violation.TooManyNodes(nodes.size, cap)).toList
    val blank = nodes.collect { case n if n.kind != Kind.Answer && n.how != How.Code("vote") &&
      n.how != How.Code("pick") && n.how != How.Code("route") && n.goal.trim.isEmpty => Violation.NoGoal(n.id) }.toList
    // a goal that names a dependency but says nothing about it ("$a"): no word outside the $ids
    val pointed = nodes.collect { case n if n.kind == Kind.Derive && n.deps.nonEmpty &&
      (n.how.isInstanceOf[How.Model] || n.how == How.Tool("prog")) &&
      !"""\$[A-Za-z0-9_]+""".r.replaceAllIn(n.goal, "").exists(_.isLetter) =>
        Violation.NotSelfContained(n.id) }.toList
    // REDUNDANCY: a vote is at least two routes, and no route rests on another (else it is no second opinion)
    val votes = nodes.filter(_.how == How.Code("vote"))
    val weak = votes.collect { case n if n.deps.size < 2 => Violation.WeakVote(n.id, n.deps.size) }
    val dependent = votes.flatMap(n => n.deps.combinations(2).collect {
      case List(a, b) if rests(a).contains(b) || rests(b).contains(a) =>
        Violation.DependentVote(n.id, a, b) }).toList
    // A READER'S SYMBOLS FIT WHO READS THEM: a number taken from a choice needs an option that is a number
    def isNum(s: String): Boolean = s.trim.toDoubleOption.isDefined
    val misfit = nodes.flatMap { r => r.schema match
      case Schema.Choice(os) if !os.exists(isNum) =>
        nodes.filter(_.deps.contains(r.id)).flatMap { d =>
          val asNumber = (d.schema.isInstanceOf[Schema.Number] &&
            (d.how == How.Code("pick") || d.how == How.Code("vote"))) ||
            (d.how == How.Tool("calc") && Plan.names(d.goal, r.id))
          if asNumber then List(Violation.ChoiceNotNumber(r.id, d.id, os)) else Nil }
      case _ => Nil }
    // A ROUTE runs one of its deps by the symbol its reader gives: the options are the ids of the candidates
    val badRoutes = nodes.filter(_.how == How.Code("route")).flatMap { n =>
      val candidates = n.deps.drop(1)
      n.deps.headOption.flatMap(byId.get) match
        case None => List(Violation.BadRoute(n.id, "no dependency"))
        case Some(r) => r.schema match
          case Schema.Choice(os) =>
            val missing = os.filterNot(o => candidates.exists(_.value == o))
            if candidates.isEmpty then List(Violation.BadRoute(n.id, "no candidate after the reader"))
            else if missing.nonEmpty then List(Violation.BadRoute(n.id, s"no node ${missing.mkString(", ")}"))
            else Nil
          case s => List(Violation.BadRoute(n.id, s"the first is $s, not a choice"))
    }
    dup ++ unknown ++ cyclic ++ over ++ selfAnswer ++ none ++ shallow ++ unproved ++ exprs ++ many ++ blank ++
      pointed ++ weak ++ dependent ++ misfit ++ badRoutes

object Plan:
  /** `goal` names the id `id` as a variable ($id) */
  private[graph] def names(goal: String, id: Id): Boolean =
    Around(("""\$""" + java.util.regex.Pattern.quote(id.value)).r,
      after = c => !(c == '_' || c < 128 && c.isLetterOrDigit)).in(goal)
