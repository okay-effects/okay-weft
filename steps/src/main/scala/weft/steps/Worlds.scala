package weft.steps

import okay.proof.{Fns, Formula, Sort, Term}
import okay.proof.Formula.*
import okay.proof.Term.{D, I, V}

/** A READING TESTED ON WORLDS: for a condition, small cases of numbers in which it holds and in which it does not. Each
 * is to be judged by the SENTENCE it was made from ("Eve is 3rd, Finn 1st, Dan 2nd: is it so that Eve finished not
 * between them?"), which is another work than to write a formula: a slip of the one is not the slip of the other.
 *
 * The cases are not any: each comparison in the condition is put just at its edge (equal, one more, one less), in a
 * case where the whole hangs on it. So a wrong sign, number or name shows itself in one of them. And what the
 * condition does not forbid is shown too, two the same or a number below 0: so does a part left out. */
object Worlds:
  /** the numbers of the condition's own unknowns, and whether the condition holds there */
  final case class World(values: List[(String, Rat)], holds: Boolean)

  /** CONDITIONS OF THE SAME WORDS as one: "21 speak Polish" is `p = 21` and `p = only + pc + pg + all`, and the words
   * are true of a case where both are, not of one where the second alone is */
  def together(t: Task): List[Given] =
    def plain(q: String) = q.toLowerCase.filter(_.isLetterOrDigit)
    def share(a: Given, b: Given) =
      val (x, y) = (plain(a.quote), plain(b.quote))
      x.nonEmpty && y.nonEmpty && (x.contains(y) || y.contains(x))
    t.givens.filter(_.says.trim.nonEmpty).foldLeft(List.empty[Given]) { (made, g) =>
      val (same, others) = made.partition(share(_, g))
      val all = same :+ g
      others :+ Given(all.map(_.quote).maxBy(_.length), all.map(_.says).mkString("; "))
    }

  /** up to `most` worlds for the condition `at` of a reading */
  def of(t: Task, at: Given, most: Int = 12): List[World] =
    val st = Statement(t.unknowns.map(_.name), if t.unknowns.forall(_.integer) then Sort.Int else Sort.Dec)
    st.read(at.says).toOption.toList.flatMap { f =>
      val own = st.variables.filter(v => f.free(v) || st.definitions.exists(d => f.free.exists(named(d)) && d.of(v)))
      // what is said of these unknowns elsewhere: places from 1 to 6, no two the same
      val round = t.givens.filterNot(_ == at).flatMap(g => st.read(g.says).toOption).flatMap(Statement.parts)
        .filter(g => plain(g) && g.free.subsetOf(own.toSet)).distinct
      val integers = st.variables.zip(t.unknowns).collect { case (v, u) if u.integer => v }.toSet
      val look = Examples(own, integers, st.definitions, budget = 20_000)
      val says = st.definitions.flatMap(_.says)
      def zero(v: V) = if v.sort == Sort.Dec then D(0) else I(0)
      // numbers all different and not 0, where there are such: 0 = 23*0 + 21*0 does not tell 23 from 21
      val telling = if own.length > 5 then Nil
      else own.map(v => Lt(zero(v), v)) ++ own.combinations(2).collect { case List(v, w) => Not(Eq(v, w)) }
      def world(fs: List[Formula]): Option[Map[V, Rat]] =
        val all = fs ++ round ++ says
        look.find(all ++ telling).headOption.orElse(if telling.isEmpty then None else look.find(all).headOption)
      val edges = atoms(f).map { a =>
        val hangs = differ(put(f, a, True), put(f, a, False))
        beside(a).map(ways => ways.iterator.flatMap(w => world(List(w, hangs))).nextOption())
      }
      val free = (ways(f) ++ own.map(v => Lt(v, zero(v))) ++
        own.combinations(2).collect { case List(v, w) => Eq(v, w) }).map(w => world(List(w, f)))
      // the first edge of each comparison, then the second of each: all are spoken of before any is spoken of twice
      val found = ((0 until 3).toList.flatMap(i => edges.flatMap(_.lift(i).flatten)) ++ free.flatten)
        .map(m => World(own.map(v => v.name -> m(v)), look.truth(f, m).contains(true))).distinct
      // as many of the one kind as of the other, where there are
      val (yes, no) = found.partition(_.holds)
      val fair = yes.zipAll(no, null, null).flatMap((a, b) => List(a, b)).filter(_ != null)
      fair.take(most)
    }

  /** "if p then q": both so, where the half "and if not p" may be left out */
  private def ways(f: Formula): List[Formula] = Statement.parts(f).flatMap { p =>
    val options = Statement.options(p)
    if options.length < 2 then Nil else options.combinations(2).map(_.reduceRight(And(_, _))).toList
  }

  /** the comparisons it is made of */
  private def atoms(f: Formula): List[Formula] = (f match
    case And(a, b) => atoms(a) ++ atoms(b)
    case Or(a, b) => atoms(a) ++ atoms(b)
    case Not(g) => atoms(g)
    case Eq(_, _) | Le(_, _) | Lt(_, _) => List(f)
    case _ => Nil).distinct

  /** `f` with the comparison `a` said to be true, or false */
  private def put(f: Formula, a: Formula, as: Formula): Formula = f match
    case `a` => as
    case And(x, y) => (put(x, a, as), put(y, a, as)) match
        case (False, _) | (_, False) => False
        case (True, z) => z
        case (z, True) => z
        case (p, q) => And(p, q)
    case Or(x, y) => (put(x, a, as), put(y, a, as)) match
        case (True, _) | (_, True) => True
        case (False, z) => z
        case (z, False) => z
        case (p, q) => Or(p, q)
    case Not(x) => Statement.not(put(x, a, as))
    case _ => f
  private def differ(p: Formula, q: Formula): Formula = (p, q) match
    case (True, x) => Statement.not(x)
    case (x, True) => Statement.not(x)
    case (False, x) => x
    case (x, False) => x
    case _ => Or(And(p, Statement.not(q)), And(Statement.not(p), q))

  /** a comparison at its edge: both sides equal; the left more, by one if it can be; the left less */
  private def beside(f: Formula): List[List[Formula]] =
    def of(a: Term, b: Term) =
      val whole = !(a.free ++ b.free).exists(_.sort == Sort.Dec)
      def next(x: Term) = Term.Ap(if whole then Fns.add else Fns.dadd, List(x, if whole then I(1) else D(1)))
      List(List(Eq(a, b)), List(Eq(a, next(b)), Lt(b, a)), List(Eq(b, next(a)), Lt(a, b)))
    f match
      case Eq(a, b) => of(a, b)
      case Le(a, b) => of(a, b)
      case Lt(a, b) => of(a, b)
      case _ => Nil

  /** what one unknown can be ("0 or 1" too), or two that differ */
  private def plain(f: Formula): Boolean = f match
    case Not(Eq(_: V, _: V)) => true
    case _ => f.free.size == 1
  private def named(d: Statement.Defined): V => Boolean = d match
    case m: Statement.Mod => v => v == m.rest || v == m.times
    case p: Statement.Pick => v => v == p.value
  extension (d: Statement.Defined)
    private def of(v: V): Boolean = d match
      case m: Statement.Mod => m.of.free(v)
      case p: Statement.Pick => p.of.exists(_.free(v))
