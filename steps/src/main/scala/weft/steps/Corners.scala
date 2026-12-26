package weft.steps

import okay.proof.{Fns, Formula, Linear, Sort, Term}
import okay.proof.Formula.*
import okay.proof.Term.{I, V}

/** THE CORNERS of what linear conditions allow: the points where as many of them as there are unknowns hold with "=".
 * Exact fractions. Not all of them need fit the rest: that is for the caller to see. None where a condition is not
 * linear, or has an "or", or the choices are too many */
final class Corners(all: List[V], integers: Set[V], look: Examples) extends Engine:
  def find[A](q: Question[A]): Option[A] = q match
    // an example of fractions no search by size comes to
    case Question.Fits(facts, most) if integers.isEmpty && all.forall(_.sort != Sort.Int) =>
      Some(Corners.points(all, facts).getOrElse(Nil).filter(m => facts.forall(look.truth(_, m).contains(true)))
        .take(most))
        .filter(_.nonEmpty)
    case Question.Best(of, larger, facts, _) =>
      Corners.best(all, integers, facts, look, of, larger).filter(m =>
        // none: they may be better without end
        look.value(of, m).exists(n => look.find(Engines.beyond(of, larger, n, 1) :: facts).isEmpty))
    case _ => None

object Corners:
  private type Row = Vector[Rat] // the coefficients, then what they come to

  def points(vs: List[V], fs: List[Formula], most: Int = 20_000): Option[List[Map[V, Rat]]] =
    val rows = fs.flatMap(Statement.parts).map(f => row(vs, f).map(f.isInstanceOf[Eq] -> _))
    if rows.exists(_.isEmpty) then None
    else
      val (equal, unequal) = rows.flatten.partition(_._1)
      val from = equal.foldLeft(List.empty[Row])((b, r) => joined(b, r._2).getOrElse(b))
      val choices = unequal.map(_._2).distinct
      val need = vs.length - from.length
      if need < 0 || ways(choices.length, need) > most then None
      else
        def go(basis: List[Row], left: List[Row], need: Int): List[Map[V, Rat]] =
          if need == 0 then List(point(vs, basis))
          else
            left.tails.takeWhile(_.nonEmpty).toList.flatMap(t =>
              joined(basis, t.head).toList.flatMap(go(_, t.tail, need - 1)))
        Some(go(from, choices, need).distinct)

  /** THE BEST THERE IS under linear conditions, some of them joined by "or", some unknowns whole: the best corner;
   * where it is not whole, or breaks an "or", the parts it falls into, each by itself, those that cannot be better left
   * out. An example all the same: that nothing is better is not proved here (and better without end is not seen).
   * `parts`: how many are looked at before it is given up; the seconds are there only so that it ends */
  def best(vs: List[V], integers: Set[V], fs: List[Formula], look: Examples, of: Term, larger: Boolean,
      parts: Int = 1000, seconds: Int = 20): Option[Map[V, Rat]] =
    val until = System.nanoTime() + seconds * 1_000_000_000L
    var left = parts
    var top = Option.empty[(Rat, Map[V, Rat])]
    def above(a: Rat, b: Rat) = if larger then a.compare(b) > 0 else a.compare(b) < 0
    def among(ms: List[Map[V, Rat]]) = ms.flatMap(m => look.value(of, m).map(_ -> m))
      .reduceOption((a, b) => if above(b._1, a._1) then b else a)
    /** false: given up */
    def go(fs: List[Formula]): Boolean =
      left -= 1
      val (linear, open) = fs.flatMap(Statement.parts).map(sharp).partition {
        case Eq(_, _) | Le(_, _) | Lt(_, _) => true
        case _ => false
      }
      left >= 0 && System.nanoTime() < until && points(vs, linear).exists { all =>
        among(all.filter(m => linear.forall(look.truth(_, m).contains(true)))) match
          case Some((n, m)) if top.forall(t => above(n, t._1)) =>
            vs.find(v => integers(v) && !m(v).whole) match
              case Some(v) =>
                val below = I(m(v).n / m(v).d - (if m(v).n < 0 then 1 else 0))
                go(Le(v, below) :: fs) && go(Le(I(below.value + 1), v) :: fs)
              case None => open.find(!look.truth(_, m).contains(true)) match
                  case None => { top = Some((n, m)); true }
                  case Some(f) => ways(f).forall(o => go(o :: fs.filterNot(_ eq f)))
          case _ => true
      }
    if go(fs) then top.map(_._2) else None

  /** of whole numbers `a < b` is `a + 1 <= b` */
  private def sharp(f: Formula): Formula = f match
    case Lt(a, b) if (a.free ++ b.free).forall(_.sort == Sort.Int) => Le(Term.Ap(Fns.add, List(a, I(1))), b)
    case g => g
  private def ways(f: Formula): List[Formula] = f match
    case Not(Eq(a, b)) => List(Lt(a, b), Lt(b, a))
    case g => Statement.options(g)

  private def ways(n: Int, k: Int): BigInt = (1 to k).foldLeft(BigInt(1))((a, i) => a * (n - k + i) / i)

  private def row(vs: List[V], f: Formula): Option[Row] = f match
    case Eq(_, _) | Le(_, _) | Lt(_, _) =>
      Linear.comparison(f).filter(_._1.coeffs.keys.forall { case v: V => vs.contains(v); case _ => false }).map {
        (form, _, _) =>
          vs.map(v => form.coeffs.get(v).fold(Rat.zero)(c => Rat.of(BigDecimal(c)))).toVector :+
            (Rat.zero - Rat.of(BigDecimal(form.const)))
      }
    case _ => None

  /** with `r` too, each row the only one with its first unknown; None: `r` says nothing new, or cannot
   * hold with them */
  private def joined(basis: List[Row], r: Row): Option[List[Row]] =
    def lead(x: Row) = x.indexWhere(_.n != 0)
    def less(x: Row, by: Row, at: Int) =
      val k = x(at)
      x.zip(by).map((a, b) => a - k * b)
    val rest = basis.foldLeft(r)((x, b) => less(x, b, lead(b)))
    val at = lead(rest)
    Option.when(at >= 0 && at < rest.length - 1) {
      val one = rest.map(_ / rest(at))
      one :: basis.map(less(_, one, at))
    }

  private def point(vs: List[V], basis: List[Row]): Map[V, Rat] =
    basis.map(b => vs(b.indexWhere(_.n != 0)) -> b.last).toMap
