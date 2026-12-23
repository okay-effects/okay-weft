package weft.graph.loop

import okay.calc.{Dim, Quantity, Units}

/** THE MODEL OF A TASK AS DATA (specs/loop.md §3): a sealed type per problem class, graphs of them. A model is written by
 * a language model under a grammar and VALIDATED before any hypothesis (specs/loop.md §4); these are the types the
 * grammar and the validator are written over.
 *
 * Rules the types keep: a number that has a unit is a `Q` (a quantity: its text AND its dimension, by okay-calc), never a
 * bare double; what the task asks for is `Ask`, always present; a graph's parts name their ends (`Node`), so a validator
 * can walk it; every field that holds something the prose said is listed by `mentions` (completeness against the prose). */

/** a quantity with its unit as written ("9 g", "2.016 g/mol", "12 V"): the text kept, the dimension known */
final case class Q(text: String, quantity: Quantity):
  def dim: Dim = quantity.dim
  def isCount: Boolean = quantity.dim == Dim.none
  override def toString: String = text

object Q:
  /** a quantity from text; none when the number or the unit does not parse (a unit okay-calc does not know is an error to
   * report, not a guess) */
  def parse(text: String): Option[Q] =
    // "$1,200" is twelve hundred; okay-calc reads a comma as a decimal one, and so does "0,250"
    val t = raw"[1-9]\d{0,2}(?:,\d{3})+".r.replaceAllIn(text.trim, _.matched.replace(",", ""))
    def of(s: String) = Quantity.parse(Plain.units(s)).map(Q(s, _))
    of(t).orElse(of(raw"(?i)\bohms?\b".r.replaceAllIn(t, "ohm")))
      // an amount of money is a plain number: "40000 rub", "$1200"
      .orElse(raw"-?\d+(?:\.\d+)?".r.findFirstIn(t).filter(n => Plain.isMoney(t.replace(n, ""))).flatMap(of))
  def count(n: Int): Q = Q(n.toString, Quantity.parse(n.toString).get)

/** WHAT THE TASK ASKS: a quantity (with its unit and the tolerance the problem allows), a count, an index, a choice among
 * finite options, a name */
enum AskKind:
  case Quantity(unit: String, relTolerance: Double)
  case Count
  case Index(from: Int)
  case Choice(options: List[String])
  /** an answer of an atomic type: a fraction, a percent, an address, a date... */
  case Typed(ty: Ty)

final case class Ask(what: String, kind: AskKind)

/** where a number or a name the model holds came from: the path inside the model, and the text as the problem would write it */
enum MentionKind:
  case Number, Name

final case class Mention(kind: MentionKind, path: String, text: String)

object Mention:
  def Number(path: String, text: String): Mention = Mention(MentionKind.Number, path, text)
  def Name(path: String, text: String): Mention = Mention(MentionKind.Name, path, text)

/** a model's graph as nodes and edges (for the consistency check: no loose end, nothing unreachable) */
final case class Graph(nodes: Set[String], edges: List[(String, String, String)])   // (from, to, label)

sealed trait Problem:
  def ask: Ask
  /** the problem class's name (the grammar's first choice): `GridPaths` is `grid-paths` */
  def classId: String = Typed.kebab(getClass.getSimpleName)
  /** every number and name the model holds that the prose stated (completeness is checked against these): a fold over the
   * model's value tree, the same for every class */
  def mentions: List[Mention] = Mentions.of(Problem.typed.toVal(this))
  /** the structure, when the class has one */
  def graph: Option[Graph] = None
  /** the things the prose gave that the model says it does not use, with why (a distractor): the validator accepts these */
  def unused: List[Unused]

/** a stated value the model does not use, with the words that say why */
final case class Unused(text: String, why: String)

// ---- chemistry: a reaction with reagents (limiting, excess, purity, yield) ------------------------------------------

final case class Species(name: String, molarMass: Q, coefficient: Int, side: Side)
enum Side:
  case Reactant, Product

/** an amount of a reagent as the prose gave it: a mass or moles, and the share that is the reagent (purity, 1 = pure) */
final case class Reagent(species: String, amount: Q, purity: Double = 1.0)

final case class Reaction(species: List[Species], reagents: List[Reagent], yieldFraction: Option[Double], ask: Ask,
    unused: List[Unused] = Nil) extends Problem:
  // a species' name is no label: it is the formula the prose writes ("O2"), so it must be there
  override def mentions: List[Mention] =
    super.mentions ++ species.zipWithIndex.map((s, i) => Mention.Name(s"species[$i].name", s.name))

// ---- a circuit: parts between nodes (a graph; not always series-parallel) -------------------------------------------

enum PartKind:
  case Resistor, Source

/** the two nodes a part connects */
final case class Ends(a: String, b: String)

final case class Part(name: String, kind: PartKind, value: Q, between: Ends)

final case class Circuit(parts: List[Part], ground: String, ask: Ask, unused: List[Unused] = Nil) extends Problem:
  override def mentions: List[Mention] = parts.zipWithIndex.flatMap((p, i) =>
    // the values only: a part's name and its nodes are labels the writer gives ("V1", "top", "mid"), mostly not in
    // the prose; asking for them refused right circuits (resistors-L1..L3 of tasks1, loop39)
    List(Mention.Number(s"parts[$i].value", p.value.text)))
  override def graph: Option[Graph] =
    Some(Graph(parts.flatMap(p => List(p.between.a, p.between.b)).toSet + ground, parts.map(p => (p.between.a, p.between.b, p.name))))

// ---- scheduling: tasks with durations and precedence on identical workers -------------------------------------------

final case class Job(name: String, hours: Q)
/** `first` must finish before `then` starts */
final case class Prec(first: String, `then`: String)

final case class Scheduling(jobs: List[Job], precedes: List[Prec], workers: Int, ask: Ask, unused: List[Unused] = Nil)
    extends Problem:
  override def graph: Option[Graph] = Some(Graph(jobs.map(_.name).toSet, precedes.map(e => (e.first, e.`then`, "before"))))

// ---- a grid of cells: paths with blocked cells and a rule -----------------------------------------------------------

enum PathRule:
  case Free
  case MaxTurns(turns: Int)

final case class Cell(row: Int, col: Int)

final case class GridPaths(rows: Int, cols: Int, start: Cell, goal: Cell, blocked: List[Cell], rule: PathRule, ask: Ask,
    unused: List[Unused] = Nil) extends Problem

// ---- statements of people who are knights or knaves -----------------------------------------------------------------

sealed trait Statement
object Statement:
  final case class IsKnight(person: String, knight: Boolean) extends Statement   // "<person> is a knight" / "is a knave"
  final case class ExactlyKnights(count: Int) extends Statement                  // "exactly <count> of us are knights"

final case class Says(speaker: String, statement: Statement)

/** `liars`: how many of the people lie, when the task itself says so (not one of them) */
final case class Statements(people: List[String], says: List[Says], ask: Ask, unused: List[Unused] = Nil,
    liars: Option[Int] = None) extends Problem:
  override def graph: Option[Graph] = Some(Graph(people.toSet, says.collect {
    case Says(a, Statement.IsKnight(b, _)) => (a, b, "says-about") }))

// ---- a loan: a rate that changes, payments, one-off payments --------------------------------------------------------

final case class RateSpan(fromMonth: Int, annualRate: Double)           // the rate from this month on (month 1 is the first)
final case class OneOff(month: Int, amount: Q, afterRegular: Boolean)   // an extra payment at the end of a month

final case class Loan(principal: Q, rates: List[RateSpan], monthlyPayment: Q, oneOffs: List[OneOff], months: Int, ask: Ask,
    unused: List[Unused] = Nil) extends Problem

// ---- a hash table: keys inserted in order, a probing rule -----------------------------------------------------------

enum ProbeRule:
  case Linear(step: Int)

final case class Hashing(size: Int, keys: List[Int], probe: ProbeRule, modulus: Int, ask: Ask, unused: List[Unused] = Nil) extends Problem

// ---- counting: sequences of a given length over a range, with constraints -------------------------------------------

enum Constraint:
  case SumIs(total: Int)
  case NoEqualNeighbours
  case Each(min: Int, max: Int)
  case Increasing(strict: Boolean)

final case class Counting(length: Int, low: Int, high: Int, constraints: List[Constraint], ask: Ask, unused: List[Unused] = Nil)
    extends Problem:
  override def mentions: List[Mention] = super.mentions ++   // "no two neighbouring numbers are equal"
    Option.when(constraints.contains(Constraint.NoEqualNeighbours))(Mention.Number("neighbours", "2"))

// ---- a table (data analysis) and the escape: stated facts as a typed graph ------------------------------------------

/** a column has an atomic type; a cell is a value of it */
final case class Column(name: String, ty: Ty = Ty.Text):
  def numeric: Boolean = ty match { case Ty.Int | Ty.Frac | Ty.Pct | Ty.Dec | Ty.Qty(_) => true; case _ => false }
final case class Table(columns: List[Column], rows: List[List[Val]], ask: Ask, unused: List[Unused] = Nil) extends Problem

/** A TABLE IS A DEPENDENT TYPE (specs/loop.md §3.5): its rows are typed by its columns — each row a tuple, one cell per
 * column, each of the type its column names (`Family.Each`). So a cell is checked, edited, put in a patch and written
 * under a grammar by its column's type; a cell written as text is still read by it. */
object Table:
  given Typed[Table] = new Typed[Table]:
    private val cols = Typed.of[List[Column]]
    private val askT = Typed.of[Ask]
    private val unusedT = Typed.of[List[Unused]]
    val rowsTy: Ty = Ty.Dep(Family.ManyOf(Family.Each(Path.root / "columns", Family.Named(Path.root / "ty"))))
    lazy val ty = Ty.Record(List("columns" -> cols.ty, "rows" -> rowsTy, "ask" -> askT.ty, "unused" -> unusedT.ty))
    def toVal(t: Table) = Val.VRec(List("columns" -> cols.toVal(t.columns), "rows" -> Val.VList(t.rows.map(Val.VList(_))),
      "ask" -> askT.toVal(t.ask), "unused" -> unusedT.toVal(t.unused)))
    def fromVal(v: Val, path: String) = v match
      case Val.VRec(fs) =>
        def f(k: String) = fs.find(_._1 == k).map(_._2).getOrElse(throw Bad(s"$k: missing"))
        val columns = cols.fromVal(f("columns"), "columns")
        val rows = f("rows") match
          case Val.VList(rs) => rs.zipWithIndex.map { (r, i) => r match
            case Val.VList(cells) => cells.zipWithIndex.map { (c, k) =>
              val ty = columns.lift(k).fold(Ty.Text)(_.ty)
              c match
                case Val.VText(t) if ty != Ty.Text => Ty.read(ty, t).fold(e => throw Bad(s"rows[$i][$k]: $e"), identity)
                case typed => typed }
            case other => throw Bad(s"rows[$i]: expected a list of cells") }
          case _ => throw Bad("rows: expected a list")
        Table(columns, rows, askT.fromVal(f("ask"), "ask"), unusedT.fromVal(f("unused"), "unused"))
      case other => throw Bad(s"$path: expected a record, found ${other.show}")

/** a fact the prose stated: a name, a value with a unit (or none), and the words of the prose */
/** a value has an atomic type and, as a logical value, no stray text */
final case class Fact(name: String, value: Option[Val], words: String)
final case class Link(from: String, to: String, relation: String)

/** THE ESCAPE: a task with no class of its own — its facts and the relations between them, as a typed graph; a task that
 * needs it is a signal for a new class (specs/loop.md §3) */
final case class Other(facts: List[Fact], links: List[Link], ask: Ask, unused: List[Unused] = Nil) extends Problem:
  override def graph: Option[Graph] = Some(Graph(facts.map(_.name).toSet, links.map(l => (l.from, l.to, l.relation))))
  // a link's ends are the facts' names, labels the writer gave: the prose need not say them either
  override def mentions: List[Mention] = super.mentions.filterNot(m => m.kind == MentionKind.Name &&
    m.path.startsWith("links[") && (m.path.endsWith(".from") || m.path.endsWith(".to")))

// ---- an assignment: people to items one to one, facts "X is (not) the Y" --------------------------------------------

/** a stated fact: `person` holds `item` (or, with `holds` false, does not) */
final case class Holds(person: String, item: String, holds: Boolean)

final case class Assignment(people: List[String], items: List[String], facts: List[Holds], ask: Ask,
    unused: List[Unused] = Nil) extends Problem

// ---- an IPv4 subnet: a host's address and its prefix length ---------------------------------------------------------

/** the address is the logical value (a 32-bit number); its text form is dotted */
/** an IPv4 address as a value of the model: type `Ty.Ip`, 32 bits */
final case class Addr(bits: Long)

final case class Subnet(address: Addr, prefix: Int, ask: Ask, unused: List[Unused] = Nil) extends Problem

// ---- a power modulo a number ----------------------------------------------------------------------------------------

final case class ModPow(base: BigInt, exponent: BigInt, modulus: BigInt, ask: Ask, unused: List[Unused] = Nil)
    extends Problem

// ---- a simply supported beam, a point load at mid-span, a rectangular section ------------------------------------

final case class Beam(length: Q, load: Q, width: Q, height: Q, modulus: Q, ask: Ask, unused: List[Unused] = Nil)
    extends Problem

// ---- a projectile: speed, angle above the horizontal, launch height, gravity; no air ------------------------------

final case class Projectile(speed: Q, angleDegrees: Double, height: Q, gravity: Q, ask: Ask,
    unused: List[Unused] = Nil) extends Problem:
  override def mentions: List[Mention] = List(Mention.Number("speed", speed.text),
    Mention.Number("angleDegrees", angleDegrees.toString), Mention.Number("height", height.text),
    Mention.Number("gravity", gravity.text))

// ---- a memory hierarchy: cache levels (hit rate, time), then memory -----------------------------------------------

final case class Level(name: String, hitRate: Double, time: Q)

final case class MemoryHierarchy(levels: List[Level], memoryTime: Q, ask: Ask, unused: List[Unused] = Nil) extends Problem:
  override def mentions: List[Mention] = levels.zipWithIndex.flatMap((l, i) =>
    List(Mention.Number(s"levels[$i].hitRate", l.hitRate.toString), Mention.Number(s"levels[$i].time", l.time.text))) :+
    Mention.Number("memoryTime", memoryTime.text)

// ---- Mendelian genetics: two parents, independent genes, n offspring, k with a phenotype -------------------------

/** the phenotype asked of one gene (its letter): dominant or recessive */
final case class Trait(gene: String, dominant: Boolean)

final case class Genetics(parent1: String, parent2: String, phenotype: List[Trait], offspring: Int, count: Int,
    atLeast: Boolean, ask: Ask, unused: List[Unused] = Nil) extends Problem:
  override def mentions: List[Mention] = List(Mention.Name("parent1", parent1), Mention.Name("parent2", parent2),
    Mention.Number("offspring", offspring.toString), Mention.Number("count", count.toString),
    Mention.Number("parents", "2"))   // a cross has two parents: "Two AaBb parents" says it, "a cross of" does not

// ---- a program the task states: what it prints, how often a statement runs -----------------------------------------

/** THE PROGRAM THE TASK STATES, written in Weft's exact Python subset (`Prog`: integers of any size, `//` for integer
 * division, `for`, `while`, `if`), ONE LINE AN ITEM, indented with spaces (a program written as one string came on one
 * line, its loop and its `answer` inside a comment: loop39p): it sets `answer` to what the task asks (the value
 * printed; a counter of a statement's runs). Its numbers are the prose's, read from the CODE, comments left out (a
 * comment may say 2^8 or "24 inclusive"), so a program that holds the answer itself (`answer = 45`) is refuted; running
 * it is the exact solver. A trace and a loop count are one class: the program is the model. */
final case class Program(python: List[String], ask: Ask, unused: List[Unused] = Nil) extends Problem:
  def source: String = python.mkString("\n")
  /** the code without its comments (a `#` outside a string to the line's end) */
  def code: String = python.map(Program.uncomment).mkString("\n")
  override def mentions: List[Mention] = List(Mention.Number("python", code))

object Program:
  def uncomment(line: String): String =
    var quote: Char = 0; var i = 0
    while i < line.length do
      val c = line(i)
      if quote != 0 then { if c == '\\' then i += 1 else if c == quote then quote = 0 }
      else if c == '"' || c == '\'' then quote = c
      else if c == '#' then return line.substring(0, i).stripTrailing
      i += 1
    line

// ---- closed forms of business, economics and statistics: each a few numbers and a formula the solver knows ------------------
// Rates are fractions (a prose 10% is held as 0.1); money and counts are plain numbers.

/** net present value: the outlay now, the flows at the ends of years 1..n, a yearly discount rate */
final case class Npv(outlay: Double, flows: List[Double], rate: Double, ask: Ask, unused: List[Unused] = Nil) extends Problem:
  override def mentions: List[Mention] = Mention.Number("outlay", Val.dec(outlay).show) ::
    Mention.Number("rate", Val.dec(rate).show) :: Mention.Number("years", flows.size.toString) ::
    // "at the ends of years 1, 2 and 3": counted, whether the prose names them or not
    flows.indices.toList.map(i => Mention.Number(s"flows[$i].size", (i + 1).toString)) :::
    flows.zipWithIndex.map((f, i) => Mention.Number(s"flows[$i]", Val.dec(f).show))

/** a deposit at a nominal yearly rate, inflation a yearly rate: the worth after `years` in today's money (or its real rate) */
final case class RealValue(principal: Double, nominalRate: Double, inflation: Double, years: Int, ask: Ask,
    unused: List[Unused] = Nil) extends Problem

enum Span:
  case Days, Weeks, Months, Years, Workdays
/** what is asked of dates: said by the model, not guessed from the words of `ask` */
enum DateWanted:
  case TheDate, TheWeekday, TimeBetween

/** a date and a period after it (`back`: before it), or two dates and the time between them, in `span` */
final case class Dates(start: java.time.LocalDate, end: Option[java.time.LocalDate], count: Int, span: Span,
    back: Boolean, wanted: DateWanted, ask: Ask, unused: List[Unused] = Nil) extends Problem

/** a quantity that grew from `start` to `end` over `years` at a constant yearly rate */
final case class Growth(start: Double, end: Double, years: Double, ask: Ask, unused: List[Unused] = Nil) extends Problem

/** economic order quantity: yearly demand, the cost of an order, the holding cost of a unit a year */
final case class Eoq(demand: Double, orderCost: Double, holdingCost: Double, ask: Ask, unused: List[Unused] = Nil) extends Problem

/** break-even: the units to reach a target profit (after a tax on profit, if any) */
final case class Breakeven(price: Double, variableCost: Double, fixedCosts: Double, targetProfit: Double, taxRate: Double,
    ask: Ask, unused: List[Unused] = Nil) extends Problem

/** price elasticity of demand: the percent change of quantity is the elasticity times the percent change of price */
final case class Elasticity(elasticity: Double, oldPrice: Double, newPrice: Double, quantity: Double, ask: Ask,
    unused: List[Unused] = Nil) extends Problem

/** numbers and a statistic of them (mean, median, standard deviation...) */
final case class Stats(values: List[Double], ask: Ask, unused: List[Unused] = Nil) extends Problem

/** a linear market: demand Q = a - bP (P the price buyers pay), supply Q = c + dP (P the price sellers receive); a per-unit tax
 * `tax` paid by the buyers on top of the sellers' price (0 if none) */
final case class Equilibrium(demandIntercept: Double, demandSlope: Double, supplyIntercept: Double, supplySlope: Double,
    tax: Double, ask: Ask, unused: List[Unused] = Nil) extends Problem

object Problem:
  /** the type of a model of a task: a sum of the classes, each named by `class` (`{"class":"hashing",...}`) */
  given typed: Typed[Problem] = Typed.deriveSum[Problem]("class", Typed.kebab)

  /** the class names the grammar's first choice offers */
  lazy val classes: List[String] = typed.ty match
    case Ty.Variant(_, cs) => cs.map(_._1)
    case _ => Nil

  /** the type of a model of one of `names` only: a writer that knows the class of its task is shown no other */
  def only(names: List[String]): Ty = typed.ty match
    case Ty.Variant(key, cs) => Ty.Variant(key, cs.filter(c => names.contains(c._1)))
    case all => all
