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
final case class Budget(steps: Long = 3_000_000L, millis: Long = 10_000L)

/** why a subsystem gave no answer, in words the one who wrote the source can act on */
enum Refusal:
  case Syntax(why: String)
  case Runtime(why: String)
  case Budgeted(what: String)
  case Unsupported(why: String)
  def message: String = this match
    case Syntax(w) => s"the source does not parse: $w"
    case Runtime(w) => s"the program failed: $w"
    case Budgeted(w) => s"the budget is spent: $w"
    case Unsupported(w) => s"not supported: $w"

/** how a source comes to be: the goal IS it (an expression), or a model writes it from the goal */
enum Writing:
  case Direct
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

  /** the subsystems that come with the graph */
  lazy val standard: Registry = Registry(Vector(CalcSystem, ProgSystem))

/** EXACT ARITHMETIC: the goal is the expression, `$id` the value of an input */
object CalcSystem extends Subsystem:
  val language: Language = Language("calc",
    "an arithmetic expression over earlier results written $id, e.g. \"($n1 + 5) / $n2 * 100\"; exact; + - * / ^ ( ) sqrt ln exp abs min max",
    Writing.Direct)
  def check(source: String, inputs: Set[String]): Either[Refusal, Unit] =
    Calc.eval(source, inputs.map(_ -> 1.0).toMap).left.map(Refusal.Syntax(_)).map(_ => ())
  def run(r: Request): Either[Refusal, Answer] =
    val t0 = System.nanoTime()
    val vars = r.inputs.flatMap((k, v) => Datum.number(v).map(k -> _))
    Calc.eval(r.source, vars).left.map(Refusal.Runtime(_)).map(x =>
      Answer(Datum.Num(x), "", 1, (System.nanoTime() - t0) / 1_000_000, Device.Cpu))

/** PROGRAMS: a model writes a Python-subset program for the goal; the machine runs it, exactly */
object ProgSystem extends Subsystem:
  val language: Language = Language("prog",
    "a small model WRITES a Python program for the goal and a machine RUNS it, exactly: use it for anything procedural or " +
      "combinatorial — simulate a loop or a hash table, count cases, number theory, bit and address arithmetic, search a small " +
      "space, a logic puzzle by trying all assignments, a physics or finance formula with units — never do such things by \"model\"; " +
      "the goal says WHAT to compute, in words, with the numbers; the results of deps are variables named by their ids",
    Writing.Written(
      "You write Python programs that compute exactly what is asked; a program is run by a machine, so do not compute by hand. " +
        "Use only the standard library (math, itertools, fractions). The known values are variables already defined. " +
        "Put the final result in a variable named answer. Reply with the program in one code block and nothing else."))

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
