package weft.graph

import okay.scala3.{Handler, In, Split, handle, perform, pure, !}
import weft.graph.{Prog => Py}

/** EXACT: THE INTERFACE BETWEEN THE GRAPH AND THE SUBSYSTEMS THAT COMPUTE (SPEC §17.8). A node of a plan whose `how` is a
 * tool names a SUBSYSTEM: a machine that gives an exact answer to a source written in its LANGUAGE — an arithmetic
 * expression, a program, later rules, constraints, units, a program in weights. The model's part is to read the problem and
 * write the source (or the planner's, when the language is simple); the machine's part is the number. Nothing else is
 * known across this line, so a new subsystem is one `Subsystem` and one line in the registry: the planner's grammar and
 * prompt, the plan check and the executor all read it from there.
 *
 * What crosses it: a `Request` (which system, the source, the inputs by name as typed `Datum`s, a `Budget`), and back an
 * `Answer` (a `Datum`, what was printed, what it cost, where it ran) or a `Refusal` that says WHY in words a model can
 * act on (the source does not parse at ...; the program failed with ...; the budget is spent) — a refusal is the feedback of
 * the write-run-repair loop, not a crash. Subsystems are pure functions of their request: the graph can run them on a
 * thread beside the models' GPU work (`Device.Cpu`) or send them elsewhere (`Device.Gpu`: a program in weights). */

/** a value across the line: exact where the machine is (integers of any size, fractions) */
enum Datum:
  case Int(v: BigInt)
  case Num(v: Double)
  case Rat(n: BigInt, d: BigInt)
  case Bool(v: Boolean)
  case Str(v: String)
  case Seq(v: Vector[Datum])
  case Nothing

object Datum:
  def show(d: Datum): String = d match
    case Int(v) => v.toString
    case Num(v) => if v == v.toLong && math.abs(v) < 1e15 then v.toLong.toString else v.toString
    case Rat(n, d) => if d == 1 then n.toString else s"$n/$d"
    case Bool(b) => if b then "True" else "False"
    case Str(s) => s
    case Seq(vs) => vs.map(show).mkString("[", ", ", "]")
    case Nothing => "None"
  /** the number a datum is, if it is one */
  def number(d: Datum): Option[Double] = d match
    case Int(v) => Some(v.toDouble)
    case Num(v) => Some(v)
    case Rat(n, dd) => Some(n.toDouble / dd.toDouble)
    case Bool(b) => Some(if b then 1.0 else 0.0)
    case _ => None

enum Device:
  case Cpu, Gpu

/** what a request may spend: steps of the machine and wall-clock time */
final case class Budget(steps: Long = 100_000_000L, millis: Long = 15_000L)

/** why a subsystem gave no answer, in words the one who wrote the source can act on */
enum Refusal:
  case Syntax(why: String)
  case Runtime(why: String)
  case Budgeted(what: String)
  case Unsupported(why: String)
  def message: String = this match
    case Syntax(w) => s"the source does not parse: $w"
    case Runtime(w) => s"the program failed: $w"
    case Budgeted(w) => s"the budget is spent: $w — enumerate less: count with dynamic programming over a small state, not every case"
    case Unsupported(w) => s"not supported: $w"

/** how a source comes to be: the goal IS it, an expression (`Direct`) or a question in words (`Words`), or a model writes
 * it from the goal */
enum Writing:
  case Direct
  case Words
  case Written(system: String)

/** a language a subsystem reads: its name (what a plan's `how` says), when to use it (the planner's prompt), how its source
 * comes to be, an example of a goal for it */
final case class Language(name: String, use: String, writing: Writing, device: Device = Device.Cpu)

final case class Request(system: String, source: String, inputs: Map[String, Datum] = Map.empty, budget: Budget = Budget())
final case class Answer(value: Datum, output: String, steps: Long, millis: Long, device: Device)

/** A SUBSYSTEM: a language and a machine for it */
trait Subsystem:
  def language: Language
  /** the source, looked at without running it (a plan is refused before it runs): the names it may use are `inputs` */
  def check(source: String, inputs: Set[String]): Either[Refusal, Unit]
  def run(request: Request): Either[Refusal, Answer]

/** the effect: what a program of the graph (a planner, an agent) asks of the subsystems */
enum Exact[X]:
  case Systems extends Exact[Vector[Language]]
  case Check(system: String, source: String, inputs: Set[String]) extends Exact[Either[Refusal, Unit]]
  case Run(request: Request) extends Exact[Either[Refusal, Answer]]

object Exact:
  def systems[R[_]](using In[Exact, R]): Vector[Language] ! R = perform[Exact](Systems)
  def check[R[_]](system: String, source: String, inputs: Set[String])(using In[Exact, R]): Either[Refusal, Unit] ! R =
    perform[Exact](Check(system, source, inputs))
  def run[R[_]](request: Request)(using In[Exact, R]): Either[Refusal, Answer] ! R = perform[Exact](Run(request))

  /** the handler: a registry of subsystems */
  final class Registry(val all: Vector[Subsystem]):
    private val by = all.map(s => s.language.name -> s).toMap
    def apply(name: String): Option[Subsystem] = by.get(name)
    def names: Vector[String] = all.map(_.language.name)
    def systems: Vector[Language] = all.map(_.language)
    def check(system: String, source: String, inputs: Set[String]): Either[Refusal, Unit] =
      by.get(system).fold[Either[Refusal, Unit]](Left(Refusal.Unsupported(s"no subsystem `$system`")))(_.check(source, inputs))
    def run(r: Request): Either[Refusal, Answer] =
      by.get(r.system).fold[Either[Refusal, Answer]](Left(Refusal.Unsupported(s"no subsystem `${r.system}`")))(_.run(r))

  def handler[R[_], Rest[_], A](h: Registry)(p: A ! R)(using Split[Exact, R, Rest]): A ! Rest =
    handle(p, Handler.tail[Exact, Rest, A, A](a => pure(a))([X] => (op: Exact[X]) => op match
      case Systems => h.systems
      case Check(s, src, in) => h.check(s, src, in)
      case Run(r) => h.run(r)))

  /** the subsystems that come with the graph, and the book this process was given, if any */
  lazy val standard: Registry =
    Registry(Vector(CalcSystem, NetSystem, RulesSystem, ProgSystem) ++ BookSystem.configured)

/** EXACT ARITHMETIC ON okay-calc: the goal is an expression over `$id`s (exact fractions, with a flag
 * when a step had to be a decimal), with SI quantities (`5[V]`, an input "100 km/h"; dimensions are checked), a unit to
 * answer in (`... in km/h`), or an equation for one unknown (`$total = $price * x`, inverted and solved) */
object CalcSystem extends Subsystem:
  import okay.calc.{Dim, Expr, Quantity, Rational, SiUnit, Units}

  val language: Language = Language("calc",
    "exact arithmetic, the goal is ONLY the formula: numbers and earlier results written $id, e.g. \"($n1 + 5) / $n2 * 100\"; " +
      "+ - * / ^ ( ) sqrt ln exp sin cos tan abs min max pi, 30° for degrees; with units: 5[V] / 100[ohm] in mA; " +
      "or an equation for one unknown x: \"$total = $price * x\"",
    Writing.Direct)

  private enum Parsed:
    case Value(e: Expr, unit: Option[SiUnit])
    case Solve(left: Expr, right: Expr)

  private def parsed(source: String): Either[Refusal, Parsed] =
    val (body, unit) = source.lastIndexOf(" in ") match
      case -1 => (source, None)
      case i => (source.take(i), Some(source.drop(i + 4).trim))
    for
      u <- unit match
        case None => Right(None)
        case Some(t) => Units.parse(t).map(x => Right(Some(x))).getOrElse(Left(Refusal.Syntax(s"unknown unit `$t`")))
      p <- body.split("=", -1) match
        case Array(e) => Expr.parse(e).left.map(Refusal.Syntax(_)).map(Parsed.Value(_, u))
        case Array(l, r) =>
          for a <- Expr.parse(l).left.map(Refusal.Syntax(_)); b <- Expr.parse(r).left.map(Refusal.Syntax(_))
          yield Parsed.Solve(a, b)
        case _ => Left(Refusal.Syntax("more than one `=`"))
    yield p

  /** the expression to evaluate: the formula itself, or an equation inverted for its one unknown */
  private def formula(p: Parsed, known: Set[String]): Either[Refusal, (Expr, Option[SiUnit])] = p match
    case Parsed.Value(e, u) =>
      e.vars.distinct.find(!known(_)).fold[Either[Refusal, (Expr, Option[SiUnit])]](Right((e, u)))(v =>
        Left(Refusal.Syntax(s"no value for $$$v (a goal reads only its dependencies; known: ${known.mkString(", ")})")))
    case Parsed.Solve(l, r) =>
      (l.vars ++ r.vars).distinct.filterNot(known) match
        case Vector(x) if (l.vars ++ r.vars).count(_ == x) == 1 =>
          (if l.vars.contains(x) then Expr.isolate(l, r, x) else Expr.isolate(r, l, x)).left.map(Refusal.Syntax(_)).map((_, None))
        case Vector() => Left(Refusal.Syntax("an equation needs one unknown that is not an input"))
        case xs => Left(Refusal.Syntax(
          s"an equation needs exactly one unknown that occurs once; found ${xs.mkString(", ")}"))

  def check(source: String, inputs: Set[String]): Either[Refusal, Unit] =
    parsed(source).flatMap(formula(_, inputs)).map(_ => ())

  private def quantity(d: Datum): Option[Quantity] = d match
    case Datum.Int(v) => Some(Quantity(Rational(v), Dim.none))
    case Datum.Num(v) if !v.isNaN && !v.isInfinite => Some(Quantity(Rational.of(BigDecimal(v)), Dim.none))
    case Datum.Rat(n, dd) => Some(Quantity(Rational(n, dd), Dim.none))
    case Datum.Str(s) => Quantity.parse(s)
    case _ => None

  def run(r: Request): Either[Refusal, Answer] =
    val t0 = System.nanoTime()
    val qs = r.inputs.flatMap((k, v) => quantity(v).map(k -> _))
    for
      p <- parsed(r.source)
      f <- formula(p, qs.keySet)
      (e, unit) = f
      d <- Expr.dim(e, qs.map((k, q) => k -> q.dim)).left.map(Refusal.Runtime(_))
      v <- Expr.eval(e, qs.map((k, q) => k -> q.value)).left.map(Refusal.Runtime(_))
      shown <- unit match
        case None => Right(v._1)
        case Some(u) if u.dim == d => Right(v._1 / u.scale)
        case Some(u) => Left(Refusal.Runtime(s"the result has dimension $d, not that of ${u.name}"))
    yield
      val value =
        if v._2 then Datum.Num(shown.toBigDecimal.toDouble)
        else if shown.d == 1 then Datum.Int(shown.n)
        else Datum.Rat(shown.n, shown.d)
      Answer(value, "", 1, (System.nanoTime() - t0) / 1_000_000, Device.Cpu)

/** PROGRAMS: a model writes a Python-subset program for the goal; the machine runs it, exactly */
object ProgSystem extends Subsystem:
  val language: Language = Language("prog",
    "a small model WRITES a Python program for the goal and a machine RUNS it, exactly: use it for anything procedural or " +
      "combinatorial — simulate a loop or a hash table, count cases, number theory, bit and address arithmetic, search a small " +
      "space, a logic puzzle by trying all assignments, a physics or finance formula with units — never do such things by \"model\"; " +
      "the goal says WHAT to compute, in words, with the numbers; the results of deps are variables named by their ids. " +
      "Give it the WHOLE self-contained computation up to the quantity the problem asks for, with every given number in the goal " +
      "— never one sub-step to be finished by calc: the program is better at the whole than at a piece",
    Writing.Written(
      "You write Python programs that compute exactly what is asked; a program is run by a machine, so do not compute by hand. " +
        "Compute the WHOLE thing the step asks, from the given numbers, in one program. Recipes: parallel resistors 1/R = sum of " +
        "1/Ri, then series add, current I = V / R_total; an average access time with levels is t1 + (1 - h1) * (t2 + (1 - h2) * " +
        "(t3 + ...)) when each level's time is paid on every access that reaches it (stop at memory, which always hits); a " +
        "reaction with a limiting reagent: moles of each reagent divided by its coefficient in the equation, the smallest is limiting, the product's moles = that extent times the product's coefficient (never the moles of one reagent alone), mass = moles times molar mass; a " +
        "quantity with a unit conversion: convert first, compute, convert back; use fractions.Fraction for an exact fraction; " +
        "a percentage is a fraction of 100; never round the result, even when the problem says a rounding is enough or a tolerance is allowed: keep the full value (a rounding is the reader's business). " +
        "Counting sequences or arrangements under constraints: write a dynamic program over (position, last value, running sum), AND a brute-force count by itertools.product for a SMALL instance of the same shape (shorter, smaller range), assert that they agree, and only then print the DP for the real size; if the real size is under about two million tuples, brute force it directly. " +
        "Use only the standard library (math, itertools, fractions). The known values are variables already defined. " +
        "Put the final result in a variable named answer: COMPUTE it with code (loops, arithmetic, dictionaries) from the given numbers - " +
        "an answer that is a literal you worked out or guessed in your head, like answer = \"7\", is rejected. Reply with only the program text: no code fence, no explanation."))

  private def toV(d: Datum): Py.V = d match
    case Datum.Int(v) => Py.I(v)
    case Datum.Num(v) => if v == v.toLong && math.abs(v) < 1e15 then Py.I(BigInt(v.toLong)) else Py.F(v)
    case Datum.Rat(n, dd) => Py.Q(n, dd)
    case Datum.Bool(b) => Py.B(b)
    case Datum.Str(s) => Py.S(s)
    case Datum.Seq(vs) => Py.L(vs.map(toV))
    case Datum.Nothing => Py.NoneV
  private def fromV(v: Py.V): Datum = v match
    case Py.I(i) => Datum.Int(i)
    case Py.F(f) => Datum.Num(f)
    case Py.B(b) => Datum.Bool(b)
    case Py.S(s) => Datum.Str(s)
    case Py.Q(n, d) => Datum.Rat(n, d)
    case Py.L(xs, _) => Datum.Seq(xs.map(fromV))
    case Py.NoneV => Datum.Nothing
    case other => Datum.Str(Py.show(other))

  def check(source: String, inputs: Set[String]): Either[Refusal, Unit] = Py.parse(source).left.map(Refusal.Syntax(_))

  def run(r: Request): Either[Refusal, Answer] =
    val t0 = System.nanoTime()
    Py.execute(r.source, r.inputs.map((k, v) => k -> toV(v)), r.budget.steps, r.budget.millis) match
      case Right((v, out, steps)) => Right(Answer(fromV(v), out, steps, (System.nanoTime() - t0) / 1_000_000, Device.Cpu))
      case Left(Py.Failure.Parse(w)) => Left(Refusal.Syntax(w))
      case Left(Py.Failure.Budget(w)) => Left(Refusal.Budgeted(w))
      case Left(Py.Failure.Runtime(w)) => Left(Refusal.Runtime(w))

/** THE SEAM between a node's values and a subsystem's data: one place for both directions, so nothing is rounded on the
 * way (a `Value.Rat` is a `Datum.Rat`) and no node kind has its own conversion */
object Bridge:
  /** a job's inputs by node id; a number a model wrote as text ("8", "3.2", "1,200") is that number, exactly */
  def inputs(j: Job): Map[String, Datum] = j.inputs.collect {
    case (id, r) if r.status != Status.Failed => id.value -> (r.value match
      case Value.Str(t) => text(t).getOrElse(Datum.Str(t))
      case v => Value.datum(v)) }

  private def text(t: String): Option[Datum] =
    scala.util.Try(BigDecimal(t.trim.replace(",", ""))).toOption.map { b =>
      val u = b.bigDecimal.stripTrailingZeros
      if u.scale <= 0 then Datum.Int(BigInt(u.toBigIntegerExact)) else Datum.Rat(BigInt(u.unscaledValue), BigInt(10).pow(u.scale)) }

  /** a machine's datum as the node's kind of value: a number as the exact number, words read as a model's would be */
  def value(d: Datum, s: Schema): Value = (d, s) match
    case (Datum.Str(t), _) => RemoteExec.read(t, s)
    case (x, Schema.Number(_)) => Datum.number(x).map(_ => Value.of(x)).getOrElse(RemoteExec.read(Datum.show(x), s))
    case (x, _) => RemoteExec.read("Answer: " + Datum.show(x), s)
