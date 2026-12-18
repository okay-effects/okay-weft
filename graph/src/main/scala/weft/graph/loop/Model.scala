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
  def parse(text: String): Option[Q] = Quantity.parse(text.trim).map(Q(text.trim, _))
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
  /** the problem class's name (the grammar's first choice) */
  def classId: String
  /** every number and name the model holds that the prose stated: completeness is checked against these */
  def mentions: List[Mention]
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
  def classId = "reaction"
  def mentions: List[Mention] =
    species.zipWithIndex.flatMap((s, i) => List(Mention.Name(s"species[$i].name", s.name), Mention.Number(s"species[$i].molarMass", s.molarMass.text),
      Mention.Number(s"species[$i].coefficient", s.coefficient.toString))) ++
      reagents.zipWithIndex.flatMap((r, i) => List(Mention.Number(s"reagents[$i].amount", r.amount.text)) ++
        Option.when(r.purity != 1.0)(Mention.Number(s"reagents[$i].purity", r.purity.toString))) ++
      yieldFraction.map(y => Mention.Number("yieldFraction", y.toString)).toList

// ---- a circuit: parts between nodes (a graph; not always series-parallel) -------------------------------------------

enum PartKind:
  case Resistor, Source

final case class Part(name: String, kind: PartKind, value: Q, between: (String, String))

final case class Circuit(parts: List[Part], ground: String, ask: Ask, unused: List[Unused] = Nil) extends Problem:
  def classId = "circuit"
  def mentions: List[Mention] = parts.zipWithIndex.flatMap((p, i) =>
    // the values only: a part's name and its nodes are labels the writer gives ("V1", "top", "mid"), mostly not in
    // the prose; asking for them refused right circuits (resistors-L1..L3 of tasks1, loop39)
    List(Mention.Number(s"parts[$i].value", p.value.text)))
  override def graph: Option[Graph] =
    Some(Graph(parts.flatMap(p => List(p.between._1, p.between._2)).toSet + ground, parts.map(p => (p.between._1, p.between._2, p.name))))

// ---- scheduling: tasks with durations and precedence on identical workers -------------------------------------------

final case class Job(name: String, hours: Q)

final case class Scheduling(jobs: List[Job], precedes: List[(String, String)], workers: Int, ask: Ask, unused: List[Unused] = Nil)
    extends Problem:
  def classId = "scheduling"
  def mentions: List[Mention] = jobs.zipWithIndex.flatMap((j, i) =>
    List(Mention.Name(s"jobs[$i].name", j.name), Mention.Number(s"jobs[$i].hours", j.hours.text))) ++
    precedes.zipWithIndex.flatMap((e, i) => List(Mention.Name(s"precedes[$i]._1", e._1), Mention.Name(s"precedes[$i]._2", e._2))) :+
    Mention.Number("workers", workers.toString)
  override def graph: Option[Graph] = Some(Graph(jobs.map(_.name).toSet, precedes.map((a, b) => (a, b, "before"))))

// ---- a grid of cells: paths with blocked cells and a rule -----------------------------------------------------------

enum PathRule:
  case Free
  case MaxTurns(turns: Int)

final case class Cell(row: Int, col: Int)

final case class GridPaths(rows: Int, cols: Int, start: Cell, goal: Cell, blocked: List[Cell], rule: PathRule, ask: Ask,
    unused: List[Unused] = Nil) extends Problem:
  def classId = "grid-paths"
  def mentions: List[Mention] =
    List(Mention.Number("rows", rows.toString), Mention.Number("cols", cols.toString),
      Mention.Number("start", s"(${start.row},${start.col})"), Mention.Number("goal", s"(${goal.row},${goal.col})")) ++
      blocked.zipWithIndex.map((c, i) => Mention.Number(s"blocked[$i]", s"(${c.row},${c.col})")) ++
      (rule match { case PathRule.MaxTurns(t) => List(Mention.Number("rule.turns", t.toString)); case _ => Nil })

// ---- statements of people who are knights or knaves -----------------------------------------------------------------

sealed trait Statement
object Statement:
  final case class IsKnight(person: String, knight: Boolean) extends Statement   // "<person> is a knight" / "is a knave"
  final case class ExactlyKnights(count: Int) extends Statement                  // "exactly <count> of us are knights"

final case class Says(speaker: String, statement: Statement)

final case class Statements(people: List[String], says: List[Says], ask: Ask, unused: List[Unused] = Nil) extends Problem:
  def classId = "statements"
  def mentions: List[Mention] =
    people.zipWithIndex.map((p, i) => Mention.Name(s"people[$i]", p)) ++ says.zipWithIndex.flatMap((s, i) =>
      Mention.Name(s"says[$i].speaker", s.speaker) :: (s.statement match
        case Statement.IsKnight(p, _) => List(Mention.Name(s"says[$i].person", p))
        case Statement.ExactlyKnights(c) => List(Mention.Number(s"says[$i].count", c.toString))))
  override def graph: Option[Graph] = Some(Graph(people.toSet, says.collect {
    case Says(a, Statement.IsKnight(b, _)) => (a, b, "says-about") }))

// ---- a loan: a rate that changes, payments, one-off payments --------------------------------------------------------

final case class RateSpan(fromMonth: Int, annualRate: Double)           // the rate from this month on (month 1 is the first)
final case class OneOff(month: Int, amount: Q, afterRegular: Boolean)   // an extra payment at the end of a month

final case class Loan(principal: Q, rates: List[RateSpan], monthlyPayment: Q, oneOffs: List[OneOff], months: Int, ask: Ask,
    unused: List[Unused] = Nil) extends Problem:
  def classId = "loan"
  def mentions: List[Mention] =
    List(Mention.Number("principal", principal.text), Mention.Number("monthlyPayment", monthlyPayment.text), Mention.Number("months", months.toString)) ++
      rates.zipWithIndex.flatMap((r, i) => List(Mention.Number(s"rates[$i].fromMonth", r.fromMonth.toString), Mention.Number(s"rates[$i].annualRate", r.annualRate.toString))) ++
      oneOffs.zipWithIndex.flatMap((o, i) => List(Mention.Number(s"oneOffs[$i].month", o.month.toString), Mention.Number(s"oneOffs[$i].amount", o.amount.text)))

// ---- a hash table: keys inserted in order, a probing rule -----------------------------------------------------------

enum ProbeRule:
  case Linear(step: Int)

final case class Hashing(size: Int, keys: List[Int], probe: ProbeRule, modulus: Int, ask: Ask, unused: List[Unused] = Nil) extends Problem:
  def classId = "hashing"
  def mentions: List[Mention] =
    List(Mention.Number("size", size.toString), Mention.Number("modulus", modulus.toString)) ++
      keys.zipWithIndex.map((k, i) => Mention.Number(s"keys[$i]", k.toString)) ++
      (probe match { case ProbeRule.Linear(s) => List(Mention.Number("probe.step", s.toString)) })

// ---- counting: sequences of a given length over a range, with constraints -------------------------------------------

enum Constraint:
  case SumIs(total: Int)
  case NoEqualNeighbours
  case Each(min: Int, max: Int)
  case Increasing(strict: Boolean)

final case class Counting(length: Int, low: Int, high: Int, constraints: List[Constraint], ask: Ask, unused: List[Unused] = Nil)
    extends Problem:
  def classId = "counting"
  def mentions: List[Mention] =
    List(Mention.Number("length", length.toString), Mention.Number("low", low.toString), Mention.Number("high", high.toString)) ++
      constraints.zipWithIndex.collect { case (Constraint.SumIs(t), i) => Mention.Number(s"constraints[$i].total", t.toString) }

// ---- a table (data analysis) and the escape: stated facts as a typed graph ------------------------------------------

/** a column has an atomic type; a cell is a value of it */
final case class Column(name: String, ty: Ty = Ty.Text):
  def numeric: Boolean = ty match { case Ty.Int | Ty.Frac | Ty.Pct | Ty.Dec | Ty.Qty(_) => true; case _ => false }
final case class Table(columns: List[Column], rows: List[List[Val]], ask: Ask, unused: List[Unused] = Nil) extends Problem:
  def classId = "table"
  def mentions: List[Mention] =
    columns.zipWithIndex.map((c, i) => Mention.Name(s"columns[$i]", c.name)) ++
      rows.zipWithIndex.flatMap((r, i) => r.zipWithIndex.map((v, j) => Mention.Number(s"rows[$i][$j]", v.show)))

/** a fact the prose stated: a name, a value with a unit (or none), and the words of the prose */
/** a value has an atomic type and, as a logical value, no stray text */
final case class Fact(name: String, value: Option[Val], words: String)
final case class Link(from: String, to: String, relation: String)

/** THE ESCAPE: a task with no class of its own — its facts and the relations between them, as a typed graph; a task that
 * needs it is a signal for a new class (specs/loop.md §3) */
final case class Other(facts: List[Fact], links: List[Link], ask: Ask, unused: List[Unused] = Nil) extends Problem:
  def classId = "other"
  def mentions: List[Mention] = facts.zipWithIndex.flatMap((f, i) =>
    Mention.Name(s"facts[$i].name", f.name) :: f.value.map(v => Mention.Number(s"facts[$i].value", v.show)).toList)
  override def graph: Option[Graph] = Some(Graph(facts.map(_.name).toSet, links.map(l => (l.from, l.to, l.relation))))

// ---- an assignment: people to items one to one, facts "X is (not) the Y" --------------------------------------------

/** a stated fact: `person` holds `item` (or, with `holds` false, does not) */
final case class Holds(person: String, item: String, holds: Boolean)

final case class Assignment(people: List[String], items: List[String], facts: List[Holds], ask: Ask,
    unused: List[Unused] = Nil) extends Problem:
  def classId = "assignment"
  def mentions: List[Mention] =
    Mention.Number("people.size", people.size.toString) :: Mention.Number("items.size", items.size.toString) ::
      people.zipWithIndex.map((p, i) => Mention.Name(s"people[$i]", p)) ++
      items.zipWithIndex.map((x, i) => Mention.Name(s"items[$i]", x)) ++
      facts.zipWithIndex.flatMap((f, i) =>
        List(Mention.Name(s"facts[$i].person", f.person), Mention.Name(s"facts[$i].item", f.item)))

// ---- an IPv4 subnet: a host's address and its prefix length ---------------------------------------------------------

/** the address is the logical value (a 32-bit number); its text form is dotted */
final case class Subnet(address: Long, prefix: Int, ask: Ask, unused: List[Unused] = Nil) extends Problem:
  def classId = "subnet"
  def mentions: List[Mention] = List(Mention.Number("address", Ip4.show(address)), Mention.Number("prefix", prefix.toString))

// ---- a power modulo a number ----------------------------------------------------------------------------------------

final case class ModPow(base: BigInt, exponent: BigInt, modulus: BigInt, ask: Ask, unused: List[Unused] = Nil)
    extends Problem:
  def classId = "modpow"
  def mentions: List[Mention] =
    List(Mention.Number("base", base.toString), Mention.Number("exponent", exponent.toString),
    Mention.Number("modulus", modulus.toString))

// ---- a simply supported beam, a point load at mid-span, a rectangular section ------------------------------------

final case class Beam(length: Q, load: Q, width: Q, height: Q, modulus: Q, ask: Ask, unused: List[Unused] = Nil)
    extends Problem:
  def classId = "beam"
  def mentions: List[Mention] = List("length" -> length, "load" -> load, "width" -> width, "height" -> height,
    "modulus" -> modulus).map((n, q) => Mention.Number(n, q.text))

// ---- a projectile: speed, angle above the horizontal, launch height, gravity; no air ------------------------------

final case class Projectile(speed: Q, angleDegrees: Double, height: Q, gravity: Q, ask: Ask,
    unused: List[Unused] = Nil) extends Problem:
  def classId = "projectile"
  def mentions: List[Mention] = List(Mention.Number("speed", speed.text),
    Mention.Number("angleDegrees", angleDegrees.toString), Mention.Number("height", height.text),
    Mention.Number("gravity", gravity.text))

// ---- a memory hierarchy: cache levels (hit rate, time), then memory -----------------------------------------------

final case class Level(name: String, hitRate: Double, time: Q)

final case class MemoryHierarchy(levels: List[Level], memory: Q, ask: Ask, unused: List[Unused] = Nil) extends Problem:
  def classId = "memory-hierarchy"
  def mentions: List[Mention] = levels.zipWithIndex.flatMap((l, i) =>
    List(Mention.Number(s"levels[$i].hitRate", l.hitRate.toString), Mention.Number(s"levels[$i].time", l.time.text))) :+
    Mention.Number("memory", memory.text)

// ---- Mendelian genetics: two parents, independent genes, n offspring, k with a phenotype -------------------------

/** the phenotype asked of one gene (its letter): dominant or recessive */
final case class Trait(gene: String, dominant: Boolean)

final case class Genetics(parent1: String, parent2: String, phenotype: List[Trait], offspring: Int, count: Int,
    atLeast: Boolean, ask: Ask, unused: List[Unused] = Nil) extends Problem:
  def classId = "genetics"
  def mentions: List[Mention] = List(Mention.Name("parent1", parent1), Mention.Name("parent2", parent2),
    Mention.Number("offspring", offspring.toString), Mention.Number("count", count.toString),
    Mention.Number("parents", "2"))   // a cross has two parents: "Two AaBb parents" says it, "a cross of" does not

object Problem:
  /** the class names the grammar's first choice offers */
  val classes: List[String] =
    List("reaction", "circuit", "scheduling", "grid-paths", "statements", "loan", "hashing", "counting", "assignment",
      "subnet", "modpow", "beam", "projectile", "memory-hierarchy", "genetics", "table", "other")
