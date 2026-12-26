package weft.steps

import okay.proof.{Formula, Sort, Term}
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.V

/** THE TASK AS THE KERNEL IS TOLD IT: its unknowns, its conditions each with the prose's words, what is asked; and the
 * engines, set to it. Nothing here changes but the names made for remainders, as statements that speak of them are
 * read */
private[steps] final class Posed(val task: Task, val st: Statement, val conditions: List[(String, Formula)],
    val judge: Judge):
  import Posed.*

  val asked: Either[String, Goal] = task.ask match
    case Ask.Find(ns) => Right(Goal.Values(ns.map(n => st.variables(st.names.indexOf(n)))))
    case Ask.Prove(s) => st.read(s).map(Goal.Statement(_, open = false))
    case Ask.Decide(s) => st.read(s).map(Goal.Statement(_, open = true))
    case Ask.Max(s) => st.readTerm(s).map(Goal.Bound(_, most = true))
    case Ask.Min(s) => st.readTerm(s).map(Goal.Bound(_, most = false))

  val integers = st.variables.zip(task.unknowns).collect { case (v, u) if u.integer => v }.toSet
  /** what the names made for remainders, a largest and a smallest stand for */
  def definitions: List[Formula] =
    named()
    st.definitions.flatMap(_.says)

  /** all that is given, and what else holds beside */
  def given_(more: Formula*): List[Formula] = more.toList ++ conditions.map(_._2) ++ definitions
  def engines: Engines =
    named()
    Engines.of(judge, st.variables, integers, st.definitions)
  def follows(f: Formula, known: List[Thm]): Option[Thm] = engines.follows(f, known)
  def examples(fs: List[Formula], most: Int = 1): List[Map[V, Rat]] = engines.fits(fs, most)

  /** what a term comes to in an example, and whether a formula holds there */
  def look: Examples = Examples(st.variables, integers, st.definitions)

  /** A REMAINDER OF A PRODUCT (`(a*b + a^2) mod 9`) goes by the remainders of its unknowns: they are given names, and
   * the tree goes through them as through any unknowns of few values. An unknown told by an equation, by what tells
   * it */
  private def named(): Unit =
    def spoken(v: V, seen: Set[V]): Set[V] =
      conditions.flatMap(c => Statement.parts(c._2)).collectFirst {
        case Eq(`v`, t) if Judge.product(t) && !t.free.exists(seen) => t
        case Eq(t, `v`) if Judge.product(t) && !t.free.exists(seen) => t
      }.fold(Set(v))(_.free.flatMap(spoken(_, seen + v)))
    st.definitions.collect { case m: Statement.Mod => m }.foreach { m =>
      val xs = m.of.free.flatMap(spoken(_, Set.empty))
      if (Judge.product(m.of) || xs != m.of.free) && xs.size <= 2 && m.by.pow(xs.size) <= 400 &&
        xs.forall(v => integers(v) && st.variables.contains(v))
      then xs.foreach(x => st.read(s"${x.name} mod ${m.by} = 0"))
    }

  def show(f: Formula): String = Statement.show(f, st.definitions)
  def show(m: Map[V, Rat]): String = st.variables.map(v => s"${v.name} = ${m(v)}").mkString(", ")

  /** an example met on the way: where the largest or smallest is asked, with what it comes to */
  def seen(m: Map[V, Rat]): String = show(m) + (asked match
    case Right(Goal.Bound(e, _)) => look.value(e, m).fold("")(n =>
        s" (${show(Eq(e, e)).split(" = ").head} = $n)")
    case _ => "")

  def rests(t: Thm): List[String] =
    conditions.collect { case (q, f) if t.hyps.contains(f) => s"${show(f)}  (\"$q\")" }

  /** the bound an answer states, however its number is written: "14", "x + y = 14" */
  def bound(g: Goal.Bound, text: String): Either[String, Formula] =
    raw"-?\d+(?:\.\d+)?(?:\s*/\s*\d+)?\s*$$".r.findFirstIn(text.trim).toRight("the answer is a number").flatMap(n =>
      st.read(s"(${show(Eq(g.e, g.e)).split(" = ").head}) ${if g.most then "<=" else ">="} $n")
    )

  def literal(x: V, n: BigInt): Term = if x.sort == Sort.Int then Term.I(n) else Term.D(BigDecimal(n))

private[steps] object Posed:
  enum Goal:
    case Values(vs: List[V])
    case Statement(f: Formula, open: Boolean)
    case Bound(e: Term, most: Boolean)

  /** an end, and what it was shown possible by an example of: each value answered, the bound reached, the statement
   * broken; `roots`: by real numbers no fraction is */
  final case class End(outcome: Outcome, shown: List[Formula] = Nil, roots: Boolean = false)
