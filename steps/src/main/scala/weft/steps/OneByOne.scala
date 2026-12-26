package weft.steps

import okay.proof.{Formula, Linear, Rule, Sort}
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.{D, I, V}

/** VALUES ONE BY ONE, as one does by hand: an equation with one unknown left gives its value, which is put into all the
 * rest; when none is left, an unknown of few values (or a fact with `or`) is gone through by cases, the narrowest
 * first. Each value, each putting in and each joining of cases is a theorem of the kernel, small and about little:
 * asked for all at once, the same is often not found in the time there is. */
final class OneByOne(judge: Judge, all: List[V], integers: Set[V], defined: List[Statement.Defined], seconds: Double):
  import OneByOne.*
  private val look = Examples(all, integers, defined)
  private var until = 0L
  private final class Late extends RuntimeException(null, null, false, false)

  /** `goal` from `known`, or none found */
  def prove(goal: Formula, known: List[Thm]): Option[Thm] =
    until = System.nanoTime() + (seconds * 1e9).toLong
    try go(goal, known.flatMap(judge.opened).distinctBy(_.concl), Nil).map(judge.weaken(_, goal))
    catch case _: Late => None

  /** `values`: the unknowns that are numbers already, `v = n`, put into every fact. The end: the goal, or a
   * contradiction */
  private def go(goal: Formula, facts: List[Thm], values: List[Thm]): Option[Thm] =
    if System.nanoTime() > until then throw Late()
    facts.find(_.concl == False).orElse(reached(goal, values)).orElse(
      given_(facts, values) match
        case Some(Left(no)) => Some(no)
        case Some(Right(v)) => go(goal, put(v, facts), v :: values)
        case None =>
          // by the numbers alone: each `or` and `≠` would double the cases, and those are gone through here
          judge.prove(False, facts.filter(t => Linear.comparison(t.concl).isDefined), 0.5).orElse(
            narrowest(facts).flatMap { ways =>
              val ends = Statement.options(ways.concl).iterator
                .map(o => go(goal, judge.opened(judge.assume(o)) ++ facts.filterNot(_ eq ways), values))
                .takeWhile(_.isDefined).flatten.toList
              Option.when(ends.length == Statement.options(ways.concl).length)(judge.merge(ways, ends))
            }
          )
    )

  /** the goal, or that of its options which the values make true */
  private def reached(goal: Formula, values: List[Thm]): Option[Thm] =
    val m = numbers(values)
    Statement.options(goal).find(look.truth(_, m).contains(true)).flatMap { o =>
      judge.prove(o, values.filter(t => (t.concl.free & o.free).nonEmpty), 1).map(judge.weaken(_, goal))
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
    // a remainder, a largest or smallest, of what is known by now
    def named =
      val m = numbers(values)
      defined.iterator.flatMap {
        case d: Statement.Mod => List(d.rest -> Set(d.rest, d.times))
        case d: Statement.Pick => List(d.value -> Set(d.value))
      }.filterNot((v, _) => m.contains(v)).flatMap { (v, about) =>
        look.remainders(m).get(v).flatMap(n => known(v, n, facts.filter(_.concl.free.subsetOf(about))))
      }
    solved.nextOption().orElse(named.nextOption())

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
    case f if f.free.isEmpty => look.truth(f, Map.empty) match
        case Some(true) => None
        case Some(false) => Some(f match
            case Not(g) => judge.get(Rule.NotE(t, judge.get(Rule.Compute(g))))
            case _ => judge.get(Rule.NotE(judge.get(Rule.Compute(Not(f))), t)))
        case None => Some(t)
    case _ => Some(t)

  /** the fewest cases there are: the values of an integer between its bounds, or a fact with `or` */
  private def narrowest(facts: List[Thm]): Option[Thm] =
    val ones = facts.flatMap(t => single(t).map(t -> _)).groupBy(_._2._1)
    val ranged = all.filter(_.sort == Sort.Int).flatMap { v =>
      val bounds = ones.getOrElse(v, Nil).flatMap { case (t, (_, c, k, kind)) =>
        val n = Rat.zero - Rat.of(k) / Rat.of(c)
        val strict = kind == Linear.Kind.Strict
        if kind == Linear.Kind.Equal then Nil
        else if c > 0 then List((true, if strict then n.floor + 1 else n.ceil, t))
        else List((false, if strict then n.ceil - 1 else n.floor, t))
      }
      for
        (_, lo, below) <- bounds.filter(_._1).maxByOption(_._2)
        (_, hi, above) <- bounds.filterNot(_._1).minByOption(_._2)
        if hi - lo <= Widest
      yield
        val own = facts.map(_.concl).filter(_.free == Set(v))
        val left = (lo to hi).count(n => own.forall(look.truth(_, Map(v -> Rat(n))) != Some(false)))
        (left, () =>
          if lo > hi then judge.contradiction(List(below, above))
          else judge.prove((lo to hi).map(n => Eq(v, I(n)): Formula).reduceRight(Or(_, _)), List(below, above), 2))
    }
    val ors = facts.collect { case t if t.concl.isInstanceOf[Or] => (Statement.options(t.concl).length, () => Some(t)) }
    (ranged ++ ors).minByOption(_._1).flatMap(_._2())

object OneByOne:
  /** the most values an unknown is gone through by */
  private val Widest = 40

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
