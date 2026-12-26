package weft.steps

import okay.proof.{Formula, Linear, Term}
import okay.proof.Formula.*
import okay.proof.Term.{Ap, D, I, V}

/** THAT REAL NUMBERS EXIST which no fraction is: `a + b = 18, a*b = 8`. One unknown runs, the others follow from it by
 * equations linear in them, and the one equation left changes its sign: a continuous function is zero between. Every
 * other condition is computed on the whole interval round the zero. Exact fractions throughout; that a continuous
 * function has the zero is taken from mathematics, not from the kernel. None: not shown */
final class Real(all: List[V]) extends Engine:
  import Real.*

  def find[A](q: Question[A]): Option[A] = q match
    case Question.Roots(facts) => Some(solutions(facts)).filter(_.nonEmpty)
    case _ => None

  /** an interval for every unknown, in which a real solution of `fs` lies; several solutions, several of them */
  def solutions(fs: List[Formula]): List[Map[V, Span]] =
    val parts = fs.flatMap(Statement.parts).distinct
    val eqs = parts.collect { case e: Eq => e }
    (for run <- all.iterator; last <- eqs.iterator; steps <- chain(run, eqs.filterNot(_ eq last)) yield
      val rest = parts.filterNot(p => (p eq last) || steps.exists(_._3 eq p))
      zeros(run, steps, last).filter(m => rest.forall(truth(_, m).contains(true)))
    ).find(_.nonEmpty).getOrElse(Nil)

  /** the unknowns in the order they follow from `run`: each with a constant coefficient, all by equations */
  private def chain(run: V, eqs: List[Eq]): Option[List[(V, Term, Eq, Rat)]] =
    def go(known: Set[V], left: List[Eq]): Option[List[(V, Term, Eq, Rat)]] =
      if all.forall(known) then Some(Nil)
      else
        left.iterator.flatMap(e =>
          val open = (e.a.free ++ e.b.free).filterNot(known)
          Option.when(open.size == 1)(open.head).flatMap(v =>
            Linear.comparison(e).flatMap((form, _, _) =>
              val withV = form.coeffs.filter(_._1.free.contains(v))
              Option.when(withV.keySet == Set[Term](v))((v, e.a, e, coefficient(e, v)))
            )
          )
        ).nextOption().flatMap(s => go(known + s._1, left.filterNot(_ eq s._3)).map(s :: _))
    go(Set(run), eqs)

  /** `a - b` of the equation grows by it with each 1 of `v` */
  private def coefficient(e: Eq, v: V): Rat =
    val at = (e.a.free ++ e.b.free).map(_ -> Rat.zero).toMap
    gap(e, at.updated(v, Rat.one)) - gap(e, at)
  private def gap(e: Eq, m: Map[V, Rat]): Rat = point(e.a, m) - point(e.b, m)

  private def follow(run: V, steps: List[(V, Term, Eq, Rat)], x: Rat): Map[V, Rat] =
    steps.foldLeft(Map(run -> x)) { case (m, (v, _, e, c)) =>
      m.updated(v, Rat.zero - gap(e, m.updated(v, Rat.zero)) / c)
    }
  private def spread(run: V, steps: List[(V, Term, Eq, Rat)], x: Span): Map[V, Span] =
    steps.foldLeft(Map(run -> x)) { case (m, (v, _, e, c)) =>
      val z = m.updated(v, Span(Rat.zero, Rat.zero))
      m.updated(v, (value(e.b, z) - value(e.a, z)) * Span(Rat.one / c, Rat.one / c))
    }

  private def zeros(run: V, steps: List[(V, Term, Eq, Rat)], last: Eq): List[Map[V, Span]] =
    def f(x: Rat) = gap(last, follow(run, steps, x)).n.signum
    Grid.zip(Grid.tail).flatMap { (a, b) =>
      val (fa, fb) = (f(a), f(b))
      if fa * fb >= 0 then None
      else
        var (lo, hi) = (a, b)
        for _ <- 1 to 40 do
          val mid = (lo + hi) / Rat(2)
          if f(mid) == fa then lo = mid else hi = mid
        Some(spread(run, steps, Span(lo, hi)))
    }

object Real:
  final case class Span(lo: Rat, hi: Rat):
    def +(o: Span) = Span(lo + o.lo, hi + o.hi)
    def -(o: Span) = Span(lo - o.hi, hi - o.lo)
    def *(o: Span) =
      val all = List(lo * o.lo, lo * o.hi, hi * o.lo, hi * o.hi).sortWith(_.compare(_) < 0)
      Span(all.head, all.last)
    def about: String =
      val mid = (lo + hi) / Rat(2)
      (BigDecimal(mid.n) / BigDecimal(mid.d)).setScale(4, BigDecimal.RoundingMode.HALF_UP).bigDecimal.toPlainString

  private val Grid: List[Rat] =
    val up = (0 to 60).toList ++ List(80, 120, 200, 400, 1000, 10000)
    // halves: two zeros close together are not both stepped over
    val fine = up.flatMap(n => if n < 60 then List(Rat(n), Rat(2 * n + 1, 2)) else List(Rat(n)))
    fine.tail.reverse.map(Rat.zero - _) ++ fine

  private def compute[A](t: Term, m: Map[V, A], lit: Rat => A)(op: (String, A, A) => A): A = t match
    case v: V => m(v)
    case I(n) => lit(Rat(n))
    case D(n) => lit(Rat.of(n))
    case Ap(fn, List(a, b)) => op(fn.name, compute(a, m, lit)(op), compute(b, m, lit)(op))
    case other => sys.error(s"no value of $other")
  private def point(t: Term, m: Map[V, Rat]): Rat = compute(t, m, identity) {
    case ("+" | "d+", a, b) => a + b
    case ("-" | "d-", a, b) => a - b
    case (_, a, b) => a * b
  }
  def value(t: Term, m: Map[V, Span]): Span = compute(t, m, r => Span(r, r)) {
    case ("+" | "d+", a, b) => a + b
    case ("-" | "d-", a, b) => a - b
    case (_, a, b) => a * b
  }

  /** true or false whatever the numbers in their intervals are; none: it depends */
  def truth(f: Formula, m: Map[V, Span]): Option[Boolean] =
    def gap(a: Term, b: Term) = value(b, m) - value(a, m)
    def sign(r: Rat) = r.compare(Rat.zero)
    f match
      case True => Some(true)
      case False => Some(false)
      case Lt(a, b) => val g = gap(a, b); if sign(g.lo) > 0 then Some(true) else Option.when(sign(g.hi) <= 0)(false)
      case Le(a, b) => val g = gap(a, b); if sign(g.lo) >= 0 then Some(true) else Option.when(sign(g.hi) < 0)(false)
      case Eq(a, b) =>
        val g = gap(a, b)
        if sign(g.lo) > 0 || sign(g.hi) < 0 then Some(false) else Option.when(sign(g.lo) == 0 && sign(g.hi) == 0)(true)
      case Not(g) => truth(g, m).map(!_)
      case And(a, b) => (truth(a, m), truth(b, m)) match
          case (Some(false), _) | (_, Some(false)) => Some(false)
          case (Some(true), Some(true)) => Some(true)
          case _ => None
      case Or(a, b) => (truth(a, m), truth(b, m)) match
          case (Some(true), _) | (_, Some(true)) => Some(true)
          case (Some(false), Some(false)) => Some(false)
          case _ => None
      case _ => None
