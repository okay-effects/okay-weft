package weft.steps

import okay.proof.{Fns, Formula, Infer, Kernel, Lemmas, Linarith, Linear, Omega, Rule, Sort, Term, Theory}
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.{D, I, V}
import okay.scala3.*

/** THE JUDGE: the small steps the tree of cases (`Tree`) is made of, each made by the kernel: a contradiction of
 * numbers (okay-proof's procedures find the certificate), an equation solved for an unknown, a fact taken apart, the
 * ends of cases joined. It opens no case of its own and looks for nothing: all search is the tree's. So this code can
 * miss a step; it cannot accept one that does not follow. */
final class Judge(val kernel: Kernel = Kernel(Theory.empty)):
  import Judge.*
  private val lemmas = Lemmas(kernel)

  private[steps] def get(r: Rule): Thm = kernel.derive(r).fold(why => throw Refused(why), identity)
  def assume(f: Formula): Thm = get(Rule.Assume(f))

  // CASES

  /** from `cases` (`a ∨ (b ∨ c)`) and each case's end — its contradiction, or its conclusion proved under it — the
   * disjunction of the conclusions */
  def merge(cases: Thm, ends: List[Thm]): Thm =
    val target = ends.flatMap(e => Statement.options(e.concl)).filter(_ != False).distinct match
      case Nil => False
      case cs => cs.reduceRight(Or(_, _))
    // along the disjunction as it is nested, an end for each leaf, from the left
    def go(t: Thm, es: List[Thm]): (Thm, List[Thm]) = (t.concl, es) match
      case (Or(a, b), _) =>
        val (x, more) = go(assume(a), es)
        val (y, rest) = go(assume(b), more)
        (get(Rule.OrE(t, x, y)), rest)
      case (_, e :: rest) => (cut(e, t, target), rest)
      case _ => throw Refused("as many ends as cases")
    go(cases, ends) match
      case (t, Nil) => t
      case _ => throw Refused("as many ends as cases")

  /** the one case not refuted holds */
  def onlyLeft(cases: Thm, ends: List[Thm], survivor: Int): Thm =
    val f = Statement.options(cases.concl)(survivor)
    merge(cases, ends.zipWithIndex.map((e, i) => if i == survivor then assume(f) else e))

  /** `f` supposed led to `end`: `¬f` from a contradiction, `¬f ∨ C` from a conclusion C */
  def discharge(f: Formula, end: Thm): Thm =
    val no = Statement.not(f)
    val target = if end.concl == False then no else Or(no, end.concl)
    val yes = if end.concl == False then into(end, no) else get(Rule.OrI2(no, end))
    get(Rule.OrE(lemmas.excludedMiddle(f), yes, into(denied(assume(Not(f))), target)))

  /** `goal`, where supposing `¬goal` came to a contradiction */
  def absurd(goal: Formula, no: Thm): Thm =
    if no.hyps.contains(Not(goal)) then get(Rule.Classic(get(Rule.NotI(Not(goal), no)))) else into(no, goal)

  /** `t`'s last case: its end holds with the case itself for a hypothesis */
  private def cut(e: Thm, t: Thm, target: Formula): Thm =
    val whole = into(e, target)
    if !whole.hyps.contains(t.concl) then whole else get(Rule.ImpE(get(Rule.ImpI(t.concl, whole)), t))

  /** `t`, one of the options of `target` (or a contradiction), as `target` */
  def weaken(t: Thm, target: Formula): Thm = into(t, target)

  /** `t` as one of the disjuncts of `target`; from a contradiction, anything */
  private def into(t: Thm, target: Formula): Thm =
    if t.concl == target then t
    else if t.concl == False then get(Rule.FalseE(t, target))
    else
      target match
        case Or(a, b) if within(t.concl, a) => get(Rule.OrI1(into(t, a), b))
        case Or(_, b) if !within(t.concl, b) => t.concl match
            // each of its own options is one of them
            case Or(x, y) => get(Rule.OrE(t, into(assume(x), target), into(assume(y), target)))
            case f => throw Refused(s"$f is not of $target")
        case Or(a, b) => get(Rule.OrI2(a, into(t, b)))
        case _ => throw Refused(s"${t.concl} is not of $target")

  private def within(f: Formula, of: Formula): Boolean = f == of || (of match
    case Or(a, b) => within(f, a) || within(f, b)
    case _ => false)

  /** `v = lo ∨ … ∨ v = hi`, by the facts that bound it */
  def between(v: V, lo: BigInt, hi: BigInt, below: Thm, above: Thm): Option[Thm] =
    def from(n: BigInt, least: Thm, most: Thm): Option[Thm] =
      if n == hi then Some(get(Rule.Antisym(most, least)))
      else
        val here = get(Rule.Antisym(assume(Le(v, I(n))), least))
        for
          more <- entails(Le(I(n + 1), v), List(assume(Not(Le(v, I(n))))))
          on <- from(n + 1, more, most)
        yield get(Rule.OrE(
          lemmas.excludedMiddle(Le(v, I(n))), get(Rule.OrI1(here, on.concl)), get(Rule.OrI2(here.concl, on))))
    for
      least <- entails(Le(I(lo), v), List(below))
      most <- entails(Le(v, I(hi)), List(above))
      all <- from(lo, least, most)
    yield all

  /** `v ≤ m ∨ m + 1 ≤ v` */
  def halves(v: V, m: BigInt): Option[Thm] =
    entails(Le(I(m + 1), v), List(assume(Not(Le(v, I(m)))))).map { more =>
      get(Rule.OrE(lemmas.excludedMiddle(Le(v, I(m))),
        get(Rule.OrI1(assume(Le(v, I(m))), more.concl)), get(Rule.OrI2(Le(v, I(m)), more))))
    }

  /** `a ≠ b`: less or more */
  def unequal(t: Thm): Option[Thm] = t.concl match
    case Not(Eq(a, b)) if Linear.comparison(Eq(a, b)).isDefined =>
      val goal = Or(Lt(a, b), Lt(b, a))
      opened(assume(Not(goal))) match
        case List(ge, le) => Some(absurd(goal, get(Rule.NotE(t, get(Rule.Antisym(le, ge))))))
        case _ => None
    case _ => None

  /** `⊢ ¬f` with the negation put inside, as `Statement.not` writes it */
  private def denied(t: Thm): Thm = t.concl match
    case Not(True) => get(Rule.NotE(t, get(Rule.Compute(True))))
    case Not(False) => get(Rule.Compute(True))
    case Not(Not(_)) => get(Rule.Classic(t))
    case Not(Or(a, b)) =>
      val na = get(Rule.NotI(a, get(Rule.NotE(t, get(Rule.OrI1(assume(a), b))))))
      val nb = get(Rule.NotI(b, get(Rule.NotE(t, get(Rule.OrI2(a, assume(b)))))))
      get(Rule.AndI(denied(na), denied(nb)))
    case Not(And(a, b)) =>
      val nb = denied(get(Rule.NotI(b, get(Rule.NotE(t, get(Rule.AndI(assume(a), assume(b))))))))
      val na = denied(assume(Not(a)))
      get(Rule.OrE(lemmas.excludedMiddle(a), get(Rule.OrI2(na.concl, nb)), get(Rule.OrI1(na, nb.concl))))
    case Not(f: (Le | Lt)) =>
      direct(Statement.not(f), List(t)).getOrElse(throw Refused(s"a negation not rewritten: $f"))
    case _ => t

  /** conjunctions and negations taken apart */
  def opened(t: Thm): List[Thm] = t.concl match
    case And(_, _) => opened(get(Rule.AndE1(t))) ++ opened(get(Rule.AndE2(t)))
    case True => Nil
    case Not(_) => denied(t) match
        case same if same.concl == t.concl => List(t)
        case other => opened(other)
    case _ => List(t)

  // NUMBERS

  /** a comparison (`=`, `≤`, `<`) that follows by the numbers alone */
  def entails(goal: Formula, known: List[Thm]): Option[Thm] = goal match
    case Eq(a, b) =>
      for le <- entails(Le(a, b), known); ge <- entails(Le(b, a), known) yield get(Rule.Antisym(le, ge))
    case _ => known.find(_.concl == goal).orElse(arithmetic(assume(Not(goal)) :: known).map(absurd(goal, _)))

  /** `known` contradict each other by the numbers alone: the linear ones together; then each with a product, beside the
   * linear ones of its own unknowns — products of many premises grow without end, of these few do not; then all, each
   * product taken for an unknown of its own and no square negative */
  def arithmetic(known: List[Thm]): Option[Thm] =
    val all = known.flatMap(t => Linear.comparison(t.concl).map((l, k, _) => (l, k) -> t)).distinctBy(_._1).map(_._2)
    val (products, linear) = all.partition(t => nonlinear(t.concl))
    def squared = known.flatMap(t => squares(t.concl)).distinct.take(12).map(t => get(Rule.Square(t)))
    linearly(linear, 60).orElse(
      products.sortBy(_.concl.free.size).iterator
        .flatMap(p => multiplied(p :: linear.filter(_.concl.free.subsetOf(p.concl.free)))).nextOption()
    ).orElse(if products.isEmpty then None else rational(all ++ squared).orElse(whole(all, 800)))

  /** over the rationals, at once; then the integers' complete test, a little of it */
  private def linearly(ts: List[Thm], budget: Int): Option[Thm] = rational(ts).orElse(whole(ts, budget))
  private def sort(ts: List[Thm]): Option[Sort] = ts.headOption.flatMap(t => Linear.comparison(t.concl)).map(_._3)
  // each proof is a run of its own: the caller may be a program itself (a gateway serving a request)
  private def rational(ts: List[Thm]): Option[Thm] =
    sort(ts).flatMap(Linarith.refute(Nil, ts, _, 400))
      .flatMap(p => Cek.runIsolated(Infer.by(kernel)(Linarith.emit[Infer](p))).toOption)
  private def whole(ts: List[Thm], budget: Int): Option[Thm] =
    sort(ts).filter(_ == Sort.Int).flatMap(_ => Omega.refute(Nil, ts, budget))
      .flatMap(p => Cek.runIsolated(Infer.by(kernel)(Omega.emit[Infer](p))).toOption)
  private def multiplied(ts: List[Thm]): Option[Thm] =
    sort(ts).flatMap { s =>
      val wrong = if s == Sort.Int then Lt(I(1), I(0)) else Lt(D(1), D(0))
      direct(wrong, ts).map(t => get(Rule.NotE(get(Rule.Compute(Not(wrong))), t)))
    }
  private def direct(g: Formula, known: List[Thm]): Option[Thm] =
    Linarith.decide(kernel, g, Nil, known).toOption.flatten

  /** the theorem read as `v = t`, `v` not in `t`: as it is, turned round, or a linear equation solved for an unknown
   * whose coefficient is 1 or -1 */
  def solved(t: Thm): Option[Thm] = t.concl match
    case Eq(v: V, u) if !u.free.contains(v) => Some(t)
    case Eq(u, v: V) if !u.free.contains(v) => direct(Eq(v, u), List(t))
    case e: Eq => Linear.comparison(e).flatMap { (form, _, sort) =>
        val terms = form.coeffs.toList.sortBy(_._1.key)
        terms.collectFirst {
          case (v: V, c) if c.abs.compareTo(One) == 0 && terms.forall((m, _) => m == v || !m.free.contains(v)) =>
            val rest = terms.filter(_._1 != v).map((m, k) => (m, k.multiply(c).negate))
            Eq(v, sum(rest, form.const.multiply(c).negate, sort))
        }.flatMap(direct(_, List(t)))
      }
    case _ => None

  private def sum(terms: List[(Term, java.math.BigDecimal)], const: java.math.BigDecimal, sort: Sort): Term =
    val whole = sort == Sort.Int
    def lit(d: java.math.BigDecimal): Term = if whole then I(BigInt(d.toBigIntegerExact)) else D(BigDecimal(d))
    val parts = terms.map((m, k) =>
      if k.compareTo(One) == 0 then m else Term.Ap(if whole then Fns.mul else Fns.dmul, List(lit(k), m)))
    (if const.signum == 0 && parts.nonEmpty then parts else parts :+ lit(const))
      .reduceLeft((a, b) => Term.Ap(if whole then Fns.add else Fns.dadd, List(a, b)))

object Judge:
  /** two unknowns multiplied, or one by itself */
  def product(t: Term): Boolean =
    nonlinear(Eq(t, if t.free.exists(_.sort == Sort.Dec) then D(0) else I(0)))
  private def nonlinear(f: Formula): Boolean =
    Linear.comparison(f).exists(_._1.coeffs.keysIterator.exists(m => Linear.factors(m).length > 1))

  /** the terms that are squared in it: as a factor written twice, or an unknown in a monomial */
  private def squares(f: Formula): List[Term] =
    def factors(t: Term): List[Term] = t match
      case Term.Ap(fn, List(a, b)) if fn == Fns.mul || fn == Fns.dmul => factors(a) ++ factors(b)
      case t => List(t)
    def inside(t: Term): List[Term] = t match
      case Term.Ap(_, List(a, b)) =>
        val fs = factors(t)
        fs.diff(fs.distinct).distinct ++ inside(a) ++ inside(b)
      case _ => Nil
    val written = f match
      case Eq(a, b) => inside(a) ++ inside(b)
      case Le(a, b) => inside(a) ++ inside(b)
      case Lt(a, b) => inside(a) ++ inside(b)
      case Not(g) => squares(g)
      case _ => Nil
    val monomials = Linear.comparison(f).toList.flatMap(_._1.coeffs.keys).map(Linear.factors)
    (written ++ monomials.flatMap(m => m.diff(m.distinct))).filter(_.free.nonEmpty).distinct

  private val One = java.math.BigDecimal.ONE

  /** the kernel refused a step this code thought sound: a bug here, never a wrong theorem */
  final class Refused(why: String) extends RuntimeException(why)
