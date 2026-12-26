package weft.steps

import okay.proof.{Formula, Linear, Rule, Sort}
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.{D, I, V}

/** ONE TREE OF CASES, for the search and for the proof. At each place of it the facts give what values they can (an
 * equation with one unknown left; a remainder of what is known), each put into all the rest; an equation tells one
 * unknown by the others; and when nothing more follows, an unknown of few values, or a fact with `or`, is gone through
 * by cases, the narrowest first. A place ends in a contradiction, or in values for everything: an example. So the tree
 * gone through whole is at once every answer there is and the proof that there is no other: each value, each putting in
 * and each joining of cases is a theorem of the kernel, small and about little.
 *
 * `places`: how many places of the tree are looked at before it is given up; the same on a busy machine as on an idle
 * one. The seconds are there only so that it ends. */
final class Tree(judge: Judge, all: List[V], integers: Set[V], defined: List[Statement.Defined],
    places: Int = 4000, seconds: Double = 20):
  import Tree.*
  private val look = Examples(all, integers, defined)
  private val names = all ++ defined.flatMap {
    case d: Statement.Mod => List(d.rest, d.times)
    case d: Statement.Pick => List(d.value)
  }
  private var until = 0L
  private var left = 0

  /** `goal` from `known`; or an example against it; or neither within the places there are. Its negation supposed, every
   * place of the tree is to end in a contradiction */
  def prove(goal: Formula, known: List[Thm]): Found =
    def end(values: List[Thm], facts: List[Thm]): Option[Thm] =
      val m = look.remainders(numbers(values))
      if all.forall(m.contains) && known.forall(t => look.truth(t.concl, m).contains(true)) &&
        look.truth(goal, m).contains(false)
      then throw Against(m)
      None
    run(judge.assume(Statement.not(goal)) :: known, end) match
      case Right(no) => Found.Proved(judge.absurd(goal, no))
      case Left(Some(m)) => Found.Against(m)
      case Left(None) => Found.Open

  /** EVERY VALUE `asked` CAN HAVE under `known`: `a = 1 and b = 2 or a = 2 and b = 1`, all of them and proved to be all;
   * a contradiction where there is none */
  def every(asked: List[V], known: List[Thm]): Option[Thm] =
    def end(values: List[Thm], facts: List[Thm]): Option[Thm] =
      val own = asked.flatMap(v => values.find(_.concl match { case Eq(`v`, _) => true; case _ => false }))
      // values for all that is asked, and still to be seen whether they are possible: gone on with, if not
      if own.length < asked.length || look.find(facts.map(_.concl), 1).isEmpty then None
      else Some(own.reduceRight((a, b) => judge.get(Rule.AndI(a, b))))
    run(known, end).toOption

  private def run(known: List[Thm], end: (List[Thm], List[Thm]) => Option[Thm]): Either[Option[Map[V, Rat]], Thm] =
    until = System.nanoTime() + (seconds * 1e9).toLong
    left = places
    val facts = known.flatMap(judge.opened).distinctBy(_.concl)
    try go(end, bounds(facts) ++ facts, Nil, Nil).toRight(None)
    catch
      case _: Late => Left(None)
      case a: Against => Left(Some(a.example))

  /** `values`: the unknowns that are numbers already, `v = n`, put into every fact; `told`: the equations that tell an
   * unknown by others, `v = t`, put into the facts too. The end: what `end` finds, or a contradiction */
  private def go(end: (List[Thm], List[Thm]) => Option[Thm], facts: List[Thm], values: List[Thm],
      told: List[Thm]): Option[Thm] =
    left -= 1
    if left <= 0 || System.nanoTime() > until then throw Late()
    def cases(ways: Thm, of: Thm): Option[Thm] =
      val options = Statement.options(ways.concl)
      val ends = options.iterator.map(o =>
        go(end, judge.opened(judge.assume(o)) ++ facts.filterNot(_ eq of), values, told)
      ).takeWhile(_.isDefined).flatten.toList
      Option.when(ends.length == options.length)(judge.merge(ways, ends))
    facts.find(_.concl == False).orElse(given_(facts ++ told, values) match
      case Some(Left(no)) => Some(no)
      case Some(Right(v)) => go(end, put(v, facts), v :: values, put(v, told))
      case None =>
        def tell(e: Option[Thm]) = e.flatMap(v => go(end, put(v, facts), values, v :: told))
        end(values, facts ++ told).orElse(judge.arithmetic(facts)).orElse(telling(facts, 2) match
          case None => narrowest(facts).map(cases(_, _)).getOrElse(tell(telling(facts, Int.MaxValue)))
          case pair => tell(pair)))

  /** bounds of whole unknowns that nothing says outright, where the numbers give them: `x*x + y*y = 50` */
  private def bounds(facts: List[Thm]): List[Thm] =
    val ones = facts.flatMap(t => single(t).map((v, c, _, _) => (v, c > 0))).toSet
    def implied(says: BigInt => Formula, ns: List[BigInt]) = ns.iterator.flatMap { n =>
      judge.arithmetic(judge.assume(Statement.not(says(n))) :: facts).map(judge.absurd(says(n), _))
    }.nextOption()
    names.filter(v => v.sort == Sort.Int && facts.exists(_.concl.free.contains(v))).flatMap { v =>
      (if ones((v, false)) then None else implied(n => Le(v, I(n)), Highs)) ++
        (if ones((v, true)) then None else implied(n => Le(I(n), v), Lows))
    }

  /** an unknown told by others: of an equation of up to `most` unknowns where it stands alone */
  private def telling(facts: List[Thm], most: Int): Option[Thm] =
    facts.iterator.filter(t => t.concl.isInstanceOf[Eq] && t.concl.free.size <= most).flatMap(judge.solved)
      .find(e => e.concl match
        case Eq(v: V, t) => shared.get(v).forall(t.free.contains)
        case _ => false)

  /** an unknown whose remainder is by the number another remainder is by: of all that tells it, only `v = by*q + r` says
   * something of the other */
  private lazy val shared: Map[V, V] = leaders.map(d => d._1 -> d._2.times).toMap
  private lazy val leading: Set[V] = leaders.map(_._2.rest).toSet
  private lazy val leaders: List[(V, Statement.Mod)] = defined.collect {
    case d @ Statement.Mod(v: V, by, _, _) if defined.exists {
        case o: Statement.Mod => o.by == by && (Judge.product(o.of) || (o ne d) && o.of.free != Set(v))
        case _ => false
      } => v -> d
  }

  private def numbers(values: List[Thm]): Map[V, Rat] =
    values.map(_.concl).collect { case Eq(v: V, n) => v -> look.value(n, Map.empty).get }.toMap

  /** a value the facts give at once; or that they give none, and so contradict each other */
  private def given_(facts: List[Thm], values: List[Thm]): Option[Either[Thm, Thm]] =
    def known(v: V, n: Rat, from: List[Thm]): Option[Either[Thm, Thm]] =
      literal(v, n).flatMap(x => from.find(_.concl == Eq(v, x)).orElse(judge.prove(Eq(v, x), from, 1))).map(Right(_))
    val solved = facts.iterator.flatMap { t =>
      single(t).collect { case (v, c, k, Linear.Kind.Equal) => (v, Rat.zero - Rat.of(k) / Rat.of(c), t) }
    }.flatMap { (v, n, t) =>
      if v.sort == Sort.Int && !n.whole then judge.contradiction(List(t)).map(Left(_)) else known(v, n, List(t))
    }
    // `P = 9*q + r`, all else in P a multiple of 9 too: of the numbers r is between, one is left
    def divided =
      val within = ranges(facts)
      facts.iterator.filter(_.concl.isInstanceOf[Eq]).flatMap(t =>
        Linear.comparison(t.concl).collect { case (form, _, Sort.Int) => t -> form }).flatMap {
        (t, form) =>
          val terms = form.coeffs.toList.map((m, c) => m -> BigInt(c.toBigIntegerExact))
          terms.iterator.collect { case (v: V, c) if c.abs == 1 && within.contains(v) => (v, c) }.flatMap { (v, c) =>
            val by = terms.filter(_._1 != v).map(_._2).foldLeft(BigInt(0))(_ gcd _)
            val Range(lo, below, hi, above) = within(v)
            if by <= 1 || hi - lo >= by then None
            else
              val n = lo + (-c * BigInt(form.const.toBigIntegerExact) - lo).mod(by)
              if n <= hi then known(v, Rat(n), List(t, below, above))
              else judge.arithmetic(List(t, below, above)).map(Left(_))
          }
      }
    // a remainder, a largest or smallest, of what is known by now
    def named =
      val m = numbers(values)
      defined.iterator.flatMap {
        case d: Statement.Mod => List(d.rest -> Set(d.rest, d.times))
        case d: Statement.Pick => List(d.value -> Set(d.value))
      }.filterNot((v, _) => m.contains(v)).flatMap { (v, about) =>
        look.remainders(m).get(v).flatMap(n => known(v, n, facts.filter(_.concl.free.subsetOf(about))))
      }
    solved.nextOption().orElse(named.nextOption()).orElse(divided.nextOption())

  /** the value put into every fact that speaks of it, and what is then plainly true or false let go */
  private def put(v: Thm, facts: List[Thm]): List[Thm] =
    val x = v.concl match { case Eq(x: V, _) => x; case f => sys.error(s"not a value: $f") }
    facts.flatMap { t =>
      if !t.concl.free.contains(x) then List(t)
      else reduced(judge.get(Rule.Subst(v, x, t.concl, t))).toList.flatMap(judge.opened)
    }.distinctBy(_.concl)

  /** a theorem whose parts without unknowns are worked out; None: it says nothing more */
  private def reduced(t: Thm): Option[Thm] = t.concl match
    case True => None
    case And(_, _) => (reduced(judge.get(Rule.AndE1(t))), reduced(judge.get(Rule.AndE2(t)))) match
        case (None, y) => y
        case (x, None) => x
        case (Some(x), Some(y)) =>
          Some(if x.concl == False then x else if y.concl == False then y else judge.get(Rule.AndI(x, y)))
    case Or(a, b) =>
      for x <- reduced(judge.assume(a)); y <- reduced(judge.assume(b)) yield
        if x.concl == a && y.concl == b then t
        else
          val to = List(x.concl, y.concl).filter(_ != False).distinct.reduceRightOption(Or(_, _)).getOrElse(False)
          judge.get(Rule.OrE(t, judge.weaken(x, to), judge.weaken(y, to)))
    // no unknown is left in it, though written: 2*y + 5 - 2*y = 5
    case f if f.free.nonEmpty && Linear.comparison(f).exists(_._1.isConst) =>
      if look.truth(f, f.free.map(_ -> Rat.zero).toMap).contains(true) then None else judge.contradiction(List(t))
    case f if f.free.isEmpty => look.truth(f, Map.empty) match
        case Some(true) => None
        case Some(false) => Some(f match
            case Not(g) => judge.get(Rule.NotE(t, judge.get(Rule.Compute(g))))
            case _ => judge.get(Rule.NotE(judge.get(Rule.Compute(Not(f))), t)))
        case None => Some(t)
    case _ => Some(t)

  /** whole unknowns between two numbers, and the facts that say so */
  private def ranges(facts: List[Thm]): Map[V, Range] =
    facts.flatMap(t => single(t).map(t -> _)).groupBy(_._2._1).filter(_._1.sort == Sort.Int).flatMap { (v, ones) =>
      val bounds = ones.flatMap { case (t, (_, c, k, kind)) =>
        val n = Rat.zero - Rat.of(k) / Rat.of(c)
        if kind == Linear.Kind.Equal then Nil
        else if c > 0 then List((true, if kind == Linear.Kind.Strict then n.floor + 1 else n.ceil, t))
        else List((false, if kind == Linear.Kind.Strict then n.ceil - 1 else n.floor, t))
      }
      for
        (_, lo, below) <- bounds.filter(_._1).maxByOption(_._2)
        (_, hi, above) <- bounds.filterNot(_._1).minByOption(_._2)
      yield v -> Range(lo, below, hi, above)
    }

  /** the fewest cases there are: the values of an integer between its bounds, a fact with `or`; the two halves of a
   * wide range. At last what says little of any value, and is settled by itself where the values are gone through: an
   * `or` with a `≠` in it, and a `≠`, less or more. With the fact it stands for */
  private def narrowest(facts: List[Thm]): Option[(Thm, Thm)] =
    val within = ranges(facts)
    val ranged = names.filter(_.sort == Sort.Int).flatMap { v =>
      for Range(lo, below, hi, above) <- within.get(v) yield
        if hi - lo < Few then
          val own = facts.map(_.concl).filter(_.free == Set(v))
          val left = (lo to hi).count(n => own.forall(look.truth(_, Map(v -> Rat(n))) != Some(false)))
          (BigInt(left), () =>
            if lo > hi then judge.contradiction(List(below, above))
            else judge.prove((lo to hi).map(n => Eq(v, I(n)): Formula).reduceRight(Or(_, _)), List(below, above), 2))
        else
          val m = lo + (hi - lo) / 2
          (hi - lo, () => judge.prove(Or(Le(v, I(m)), Le(I(m + 1), v)), Nil, 2))
    }
    // remainders that others hang on, before those others
    val first = ranged.zip(names.filter(v => v.sort == Sort.Int && within.contains(v)))
      .collect { case (x, v) if leading(v) => x }.minByOption(_._1)
    val (weak, strong) = facts.filter(_.concl.isInstanceOf[Or]).map(t => t -> Statement.options(t.concl))
      .partition(_._2.exists { case Not(Eq(_, _)) => true; case _ => false })
    def ors(of: List[(Thm, List[Formula])]) = of.map((t, options) => (BigInt(options.length), () => Some(t)))
    def unequal = facts.iterator.collect { case t @ Known(Not(Eq(a, b))) => t -> Or(Lt(a, b), Lt(b, a)) }
      .flatMap((t, f) => judge.prove(f, List(t), 1).map(_ -> t)).nextOption()
    first.orElse((ranged ++ ors(strong)).minByOption(_._1)).orElse(ors(weak).minByOption(_._1))
      .fold(unequal)(_._2().map(t => t -> t))

object Tree:
  /** `lo ≤ v` by the fact `below`, `v ≤ hi` by `above` */
  private final case class Range(lo: BigInt, below: Thm, hi: BigInt, above: Thm)

  enum Found:
    case Proved(thm: Thm)
    case Against(example: Map[V, Rat])
    case Open

  private final class Late extends RuntimeException(null, null, false, false)
  private final class Against(val example: Map[V, Rat]) extends RuntimeException(null, null, false, false)

  /** fewer values than this are gone through one by one, more of them by halves */
  private val Few = 9
  private val Highs = List(1, 4, 16, 64, 256, 1024).map(BigInt(_))
  private val Lows = List(BigInt(1), BigInt(0)) ++ Highs.map(-_)
  private object Known:
    def unapply(t: Thm): Some[Formula] = Some(t.concl)

  /** `0 ≤ c*v + k`, `0 < c*v + k` or `0 = c*v + k`, of one unknown */
  private def single(t: Thm): Option[(V, BigDecimal, BigDecimal, Linear.Kind)] =
    if t.concl.free.size != 1 then None
    else
      Linear.comparison(t.concl).flatMap((l, kind, _) =>
        l.coeffs.toList match
          case List((v: V, c)) => Some((v, BigDecimal(c), BigDecimal(l.const), kind))
          case _ => None)

  private def literal(v: V, n: Rat): Option[okay.proof.Term] =
    if v.sort == Sort.Int then Option.when(n.whole)(I(n.n))
    else scala.util.Try(D(BigDecimal(BigDecimal(n.n).bigDecimal.divide(BigDecimal(n.d).bigDecimal)))).toOption
