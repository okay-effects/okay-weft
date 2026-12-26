package weft.steps

import okay.proof.{Fns, Formula, Infer, Kernel, Lemmas, Linarith, Linear, Omega, Rule, Sort, Term, Theory}
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.{D, I, V}
import okay.scala3.*

/** THE JUDGE: whether a statement FOLLOWS from theorems already had. It looks for a proof — the arithmetic by
 * okay-proof's procedures, round them cases on `or` and `≠`, and known equalities put in — and every step of what it
 * finds is made by the kernel. So this code can miss a proof; it cannot accept a claim that does not follow. */
final class Judge(val kernel: Kernel = Kernel(Theory.empty), seconds: Double = 8, splits: Int = 3000):
  import Judge.*
  private val lemmas = Lemmas(kernel)

  private[steps] def get(r: Rule): Thm = kernel.derive(r).fold(why => throw Refused(why), identity)
  def assume(f: Formula): Thm = get(Rule.Assume(f))

  /** a proof of `goal` from `known` found in the time given, or none */
  def prove(goal: Formula, known: List[Thm], within: Double = seconds): Option[Thm] =
    def search(from: List[Thm], within: Double) =
      try Search(System.nanoTime() + (within * 1e9).toLong).goal(goal, from)
      catch case _: Late => None
    // the plain facts first: each `or` known, needed or not, doubles the cases of the rest
    val plain = known.filterNot(t => branching(t.concl))
    if plain.length == known.length then search(known, within)
    else search(plain, within / 4).orElse(search(known, within * 3 / 4))

  /** `known` contradict each other: the proof */
  def contradiction(known: List[Thm]): Option[Thm] = prove(False, known, math.min(seconds, 2))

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
    val rewritten = prove(no, List(assume(Not(f)))).getOrElse(throw Refused(s"a negation not rewritten: $f"))
    val target = if end.concl == False then no else Or(no, end.concl)
    val yes = if end.concl == False then into(end, no) else get(Rule.OrI2(no, end))
    get(Rule.OrE(lemmas.excludedMiddle(f), yes, into(rewritten, target)))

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

  /** an equation as `v = …` */
  def solved(t: Thm): Option[Thm] =
    try Search(System.nanoTime() + 1_000_000_000L).solved(t)
    catch case _: Late => None

  /** `known` contradict each other by the numbers alone: no case is opened */
  def arithmetic(known: List[Thm]): Option[Thm] =
    try Search(System.nanoTime() + 2_000_000_000L).arithmetic(known)
    catch case _: Late => None

  /** `goal`, where supposing `not(goal)` came to a contradiction */
  def absurd(goal: Formula, no: Thm): Thm =
    val denied = Statement.not(goal)
    if !no.hyps.contains(denied) then into(no, goal)
    else
      val rewritten = if denied == Not(goal) then assume(denied)
      else prove(denied, List(assume(Not(goal)))).getOrElse(throw Refused(s"a negation not rewritten: $goal"))
      get(Rule.OrE(lemmas.excludedMiddle(goal), assume(goal), into(cut(no, rewritten, False), goal)))

  /** conjunctions and negations taken apart */
  def opened(t: Thm): List[Thm] = t.concl match
    case And(_, _) => opened(get(Rule.AndE1(t))) ++ opened(get(Rule.AndE2(t)))
    case Not(Not(_)) => opened(get(Rule.Classic(t)))
    case Not(Or(a, b)) =>
      val na = get(Rule.NotI(a, get(Rule.NotE(t, get(Rule.OrI1(assume(a), b))))))
      val nb = get(Rule.NotI(b, get(Rule.NotE(t, get(Rule.OrI2(a, assume(b)))))))
      opened(na) ++ opened(nb)
    case True => Nil
    case _ => List(t)

  private final class Search(until: Long):
    private var left = splits
    private def tick(): Unit = if System.nanoTime() > until || left <= 0 then throw Late()

    def goal(g: Formula, known: List[Thm]): Option[Thm] =
      tick()
      known.find(_.concl == g).orElse(g match
        case True => None
        case False => falsum(known)
        case And(a, b) => for x <- goal(a, known); y <- goal(b, known) yield get(Rule.AndI(x, y))
        case _: Or => cover(g, Statement.options(g), known)
        case Not(f) => falsum(assume(f) :: known).map(e => get(Rule.NotI(f, e)))
        case _ => direct(g, Nil).orElse(
            falsum(assume(Not(g)) :: known).map(e => get(Rule.Classic(get(Rule.NotI(Not(g), e)))))
          ))

    /** one of the options holds: each in turn supposed false, and all false is a contradiction */
    private def cover(g: Formula, options: List[Formula], known: List[Thm]): Option[Thm] =
      def go(os: List[Formula], ctx: List[Thm]): Option[Thm] = os match
        case Nil => falsum(ctx).map(e => get(Rule.FalseE(e, g)))
        case o :: rest => go(rest, assume(Not(o)) :: ctx).map { no =>
            if !no.hyps.contains(Not(o)) then no
            else get(Rule.OrE(lemmas.excludedMiddle(o), into(assume(o), g), no))
          }
      go(options, known)

    private def direct(g: Formula, known: List[Thm]): Option[Thm] =
      Linarith.decide(kernel, g, Nil, known.filter(t => Linear.comparison(t.concl).isDefined)).toOption.flatten

    private val absurd = Map(Sort.Int -> Lt(I(1), I(0)), Sort.Dec -> Lt(D(1), D(0)))
    private def refuted(cs: List[Thm]): Option[Thm] =
      tick()
      cs.headOption.flatMap(t => Linear.comparison(t.concl)).map(_._3).flatMap { s =>
        direct(absurd(s), cs).map(t => get(Rule.NotE(get(Rule.Compute(Not(absurd(s)))), t)))
      }

    /** the comparisons, each polynomial once */
    private def comparisons(known: List[Thm]): List[Thm] =
      known.flatMap(t => Linear.comparison(t.concl).map((l, k, _) => (l, k) -> t)).distinctBy(_._1).map(_._2)

    /** a contradiction of the numbers, soon or not at all: the linear ones together; then each with a product, beside
     * the linear ones of its own unknowns — products of many premises grow without end, of these few do not */
    private def numbers(known: List[Thm]): Option[Thm] =
      val (products, linear) = comparisons(known).partition(nonlinear)
      whole(linear).orElse(
        products.sortBy(_.concl.free.size).iterator
          .map(p => refuted(p :: linear.filter(_.concl.free.subsetOf(p.concl.free)))).collectFirst { case Some(t) => t }
      )

    def arithmetic(known: List[Thm]): Option[Thm] =
      val (products, linear) = comparisons(known).partition(nonlinear)
      linear.headOption.flatMap(t => Linear.comparison(t.concl)).map(_._3).flatMap(sort =>
        rational(linear, sort).orElse(if sort == Sort.Int then plan2(Omega.refute(Nil, linear, 60)) else None)
      ).orElse(
        products.sortBy(_.concl.free.size).iterator
          .flatMap(p => refuted(p :: linear.filter(_.concl.free.subsetOf(p.concl.free)))).nextOption()
      ).orElse(signed(known))

    /** the squares spoken of are not negative: with them, each product of unknowns taken for an unknown of its own */
    private def signed(known: List[Thm]): Option[Thm] =
      val all = comparisons(known)
      if !all.exists(nonlinear) then None
      else
        val bases = known.flatMap(t => Judge.squares(t.concl)).distinct.take(12)
        all.headOption.flatMap(t => Linear.comparison(t.concl)).map(_._3).flatMap(sort =>
          rational(all ++ bases.flatMap(square), sort).orElse(
            if sort == Sort.Int then plan2(Omega.refute(Nil, all, 800)) else None))
    private def square(t: Term): Option[Thm] =
      val int = Linear.comparison(Eq(t, t)).exists(_._3 == Sort.Int)
      val zero: Term = if int then I(0) else D(0)
      val goal = Le(zero, Term.Ap(if int then Fns.mul else Fns.dmul, List(t, t)))
      either(Le(zero, t), a => direct(goal, List(a)), b => direct(goal, List(b)))

    /** all of them together, where no case is left to open */
    private def together(known: List[Thm]): Option[Thm] = refuted(comparisons(known))

    private def plan(p: Option[Linarith.Plan]): Option[Thm] =
      p.flatMap(p => run(Infer.by(kernel)(Linarith.emit[Infer](p))).toOption)
    private def rational(ts: List[Thm], sort: Sort): Option[Thm] =
      tick()
      plan(Linarith.refute(Nil, ts, sort, 400))

    /** linear ones: over the rationals, at once; then the integers' complete test, a little of it (a bound over three
     * unknowns can take it seconds, to no end); then their bounds halved, the rationals asked at each part */
    private def whole(ts: List[Thm]): Option[Thm] =
      ts.headOption.flatMap(t => Linear.comparison(t.concl)).map(_._3).flatMap { sort =>
        rational(ts, sort).orElse(
          if sort != Sort.Int then None
          else plan2(Omega.refute(Nil, ts, 800)).orElse(halved(ts))
        )
      }
    private def plan2(p: Option[Omega.Plan]): Option[Thm] =
      p.flatMap(p => run(Infer.by(kernel)(Omega.emit[Infer](p))).toOption)

    private def halved(ts: List[Thm]): Option[Thm] =
      def bound(out: BigInt => Formula, ns: List[BigInt]) =
        ns.find(n => rational(assume(out(n)) :: ts, Sort.Int).isDefined)
      val ranges = ts.flatMap(_.concl.free).distinct.flatMap(v =>
        for
          hi <- bound(n => Lt(I(n), v), Powers)
          lo <- bound(n => Lt(v, I(n)), Lows)
        yield (v, lo, hi)
      ).sortBy((_, lo, hi) => hi - lo)
      var nodes = 3000
      def go(ts: List[Thm], vs: List[(V, BigInt, BigInt)]): Option[Thm] =
        nodes -= 1
        if nodes <= 0 then None
        else rational(ts, Sort.Int).orElse(plan2(Omega.refute(Nil, ts, 30))).orElse(vs match
          case Nil => None
          case (_, lo, hi) :: rest if lo >= hi => go(ts, rest)
          case (v, lo, hi) :: rest =>
            val m = lo + (hi - lo) / 2
            either(Le(v, I(m)), le => go(le :: ts, (v, lo, m) :: rest), gt => go(gt :: ts, (v, m + 1, hi) :: rest)))
      if ranges.isEmpty then None else go(ts, ranges)

    /** a contradiction in `known`: opened up, the arithmetic asked, equalities put in, then cases */
    def falsum(known: List[Thm]): Option[Thm] =
      tick()
      val open = known.flatMap(opened).distinctBy(_.concl)
      open.find(_.concl == False)
        .orElse(open.collectFirst(Function.unlift(t =>
          t.concl match
            case Not(f) => open.find(_.concl == f).map(p => get(Rule.NotE(t, p)))
            case _ => None
        )))
        .orElse(numbers(open))
        .orElse(signed(open))
        .orElse {
          val puts = openings(open).map(substituted)
          puts.iterator.filterNot(_ eq open).flatMap(p => numbers(p).orElse(signed(p))).nextOption()
            // several ways: chosen again in each case
            .orElse(split(if puts.length > 1 then open else puts.head))
        }

    /** an unknown of a product with several equations for it (its remainders by 7 and by 13): each first, once */
    private def openings(open: List[Thm]): List[List[Thm]] =
      val inside = open.filter(nonlinear).flatMap(_.concl.free).toSet
      val ways = open.flatMap(t => solved(t).map(e => variable(e) -> t)).filter((v, _) => inside(v))
        .groupBy(_._1).values.filter(_.length > 1).flatMap(_.map(_._2)).take(4).toList
      if ways.isEmpty then List(open) else ways.map(t => t :: open.filterNot(_ eq t))

    /** `v = t` known: `v` replaced by `t` in the rest, so a product of unknowns becomes one of numbers. The same list
     * when there is nothing to put in */
    private def substituted(known: List[Thm]): List[Thm] =
      var ts = known
      var done = Set.empty[V]
      var going = true
      while going do
        tick()
        ts.iterator.flatMap(t => solved(t).map(t -> _)).find((_, e) =>
          !done(variable(e)) && {
            val v = variable(e);
            ts.exists(o => o.concl.free.contains(v) && o.concl != e.concl && !same(o.concl, e.concl))
          }
        ) match
          case Some((from, e)) =>
            val v = variable(e)
            done += v
            ts = ts.map(o => if (o eq from) || !o.concl.free.contains(v) then o else get(Rule.Subst(e, v, o.concl, o)))
          case None => going = false
      if done.isEmpty then known else ts
    private def variable(e: Thm): V = e.concl match
      case Eq(v: V, _) => v
      case f => throw Refused(s"not v = t: $f")
    private def same(a: Formula, b: Formula): Boolean = (a, b) match
      case (Eq(x, y), Eq(p, q)) => (x == p && y == q) || (x == q && y == p)
      case _ => false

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

    /** two cases, each of which must end in a contradiction: an `or` known, or a `≠` (less, or more) */
    private def split(known: List[Thm]): Option[Thm] =
      left -= 1
      tick()
      known.map(t => (t, t.concl)).collectFirst { case (t, Or(a, b)) => (t, a, b) } match
        case Some((t, a, b)) =>
          val rest = known.filterNot(_ eq t)
          for
            x <- falsum(assume(a) :: rest)
            y <- if x.hyps.contains(a) then falsum(assume(b) :: rest) else Some(x)
          yield if y eq x then x else get(Rule.OrE(t, x, y))
        case None => known.map(t => (t, t.concl)).collectFirst {
            case (t, Not(Eq(a, b))) if Linear.comparison(Eq(a, b)).isDefined =>
              unequal(t, a, b, known.filterNot(_ eq t))
            case (t, Not(And(a, b))) => notBoth(t, a, b, known.filterNot(_ eq t))
          }.getOrElse(narrowed(known).orElse(together(known)))

    /** products of integers, and no cases left: an integer unknown with proved bounds is halved between them until
     * each part contradicts itself — down to its single values, each put in */
    private def narrowed(known: List[Thm]): Option[Thm] =
      val vs = known.filter(nonlinear).flatMap(_.concl.free).distinct.filter(_.sort == Sort.Int)
      def bound(out: BigInt => Formula, ns: List[BigInt]): Option[(BigInt, Thm)] =
        ns.iterator.flatMap(n => numbers(assume(out(n)) :: known).map(n -> _)).nextOption()
      def turned(out: Formula, no: Thm) = direct(Statement.not(out), List(get(Rule.NotI(out, no))))
      val ranges = vs.flatMap { v =>
        for
          (hi, up) <- bound(n => Lt(I(n), v), Powers)
          (lo, down) <- bound(n => Lt(v, I(n)), Lows)
          below <- turned(Lt(v, I(lo)), down)
          above <- turned(Lt(I(hi), v), up)
        yield (v, lo, hi, below, above)
      }
      ranges.minByOption((_, lo, hi, _, _) => hi - lo).flatMap { (v, lo, hi, down, up) =>
        def halve(lo: BigInt, hi: BigInt, down: Thm, up: Thm): Option[Thm] =
          left -= 1
          tick()
          if lo == hi then falsum(direct(Eq(v, I(lo)), List(down, up)).toList ++ known)
          else numbers(down :: up :: known).orElse {
              val m = (lo + hi).bigInteger.shiftRight(1)
              either(
                Le(v, I(m)),
                le => halve(lo, m, down, le),
                gt => direct(Le(I(BigInt(m) + 1), v), List(gt)).flatMap(halve(BigInt(m) + 1, hi, _, up))
              )
            }
        halve(lo, hi, down, up)
      }

    private def nonlinear(t: Thm): Boolean = Judge.nonlinear(t.concl)
    private def nonlinear(f: Formula): Boolean = Judge.nonlinear(f)

    private def either(f: Formula, yes: Thm => Option[Thm], no: Thm => Option[Thm]): Option[Thm] =
      for a <- yes(assume(f)); b <- no(assume(Not(f)))
      yield
        if !a.hyps.contains(f) then a
        else if !b.hyps.contains(Not(f)) then b
        else get(Rule.OrE(lemmas.excludedMiddle(f), a, b))
    private def unequal(t: Thm, a: Term, b: Term, rest: List[Thm]): Option[Thm] =
      either(
        Le(a, b),
        le =>
          either(Le(b, a), ge => Some(get(Rule.NotE(t, get(Rule.Antisym(le, ge))))), lt => falsum(lt :: le :: rest)),
        gt => falsum(gt :: rest)
      )
    private def notBoth(t: Thm, a: Formula, b: Formula, rest: List[Thm]): Option[Thm] =
      either(
        a,
        x => falsum(get(Rule.NotI(b, get(Rule.NotE(t, get(Rule.AndI(x, assume(b))))))) :: x :: rest),
        n => falsum(n :: rest)
      )

object Judge:
  /** two unknowns multiplied, or one by itself */
  def product(t: Term): Boolean = 
    nonlinear(Eq(t, if t.free.exists(_.sort == Sort.Dec) then D(0) else I(0)))
  private def branching(f: Formula): Boolean = f match
    case Or(_, _) | Not(And(_, _)) => true
    case And(a, b) => branching(a) || branching(b)
    case _ => false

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

  private val Powers = List(1, 4, 16, 64, 256, 1024).map(BigInt(_))
  private val Lows = List(BigInt(1), BigInt(0)) ++ Powers.map(-_)
  private val One = java.math.BigDecimal.ONE
  private final class Late extends RuntimeException(null, null, false, false)

  /** the kernel refused a step this code thought sound: a bug here, never a wrong theorem */
  final class Refused(why: String) extends RuntimeException(why)
