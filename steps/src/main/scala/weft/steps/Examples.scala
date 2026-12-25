package weft.steps

import okay.proof.{Formula, Term}
import okay.proof.Formula.*
import okay.proof.Term.{Ap, D, I, V}

/** an exact fraction, the denominator positive */
final case class Rat private (n: BigInt, d: BigInt):
  def +(o: Rat) = Rat(n * o.d + o.n * d, d * o.d)
  def -(o: Rat) = Rat(n * o.d - o.n * d, d * o.d)
  def *(o: Rat) = Rat(n * o.n, d * o.d)
  def /(o: Rat) = Rat(n * o.d, d * o.n)
  def whole: Boolean = d == 1
  def compare(o: Rat): Int = (n * o.d).compare(o.n * d)
  override def toString = if d == 1 then n.toString else s"$n/$d"
object Rat:
  def apply(n: BigInt, d: BigInt = 1): Rat =
    val g = n.gcd(d) * (if d < 0 then -1 else 1)
    new Rat(n / g, d / g)
  val zero: Rat = Rat(0)
  val one: Rat = Rat(1)
  def of(d: BigDecimal): Rat =
    if d.scale <= 0 then Rat(d.toBigInt) else Rat(BigInt(d.bigDecimal.unscaledValue), BigInt(10).pow(d.scale))

/** EXAMPLES: numbers that make every formula true, looked for among small ones; an equation with one unknown left gives
 * it. An example found is exact (each formula computed on it). None found says only that none was found. */
final class Examples(all: List[V], integers: Set[V], defined: List[Statement.Defined] = Nil, budget: Int = 400_000):
  type Values = Map[V, Rat]

  def value(t: Term, m: Values): Option[Rat] = t match
    case v: V => m.get(v)
    case I(n) => Some(Rat(n))
    case D(n) => Some(Rat.of(n))
    case Ap(fn, List(a, b)) =>
      for x <- value(a, m); y <- value(b, m) yield fn.name match
        case "+" | "d+" => x + y
        case "-" | "d-" => x - y
        case "*" | "d*" => x * y
        case other => sys.error(s"no function $other")
    case _ => None

  /** true, false, or not known yet */
  def truth(f: Formula, m: Values): Option[Boolean] =
    def two(a: Term, b: Term)(p: Int => Boolean) = for x <- value(a, m); y <- value(b, m) yield p(x.compare(y))
    f match
      case True => Some(true)
      case False => Some(false)
      case Eq(a, b) => two(a, b)(_ == 0)
      case Lt(a, b) => two(a, b)(_ < 0)
      case Le(a, b) => two(a, b)(_ <= 0)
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

  /** up to `most` examples of `fs`, different in the task's own unknowns */
  def find(fs: List[Formula], most: Int = 1): List[Values] =
    val parts = fs.flatMap(Statement.parts)
    var out = List.empty[Values]
    var left = budget
    // rounds of growing size: the smallest examples first
    val sizes = List(4, 12, 40, 150, 1000)
    val it = sizes.iterator
    while out.length < most && left > 0 && it.hasNext do
      val size = it.next()
      val stop = left - budget / sizes.length
      def go(m0: Values): Unit =
        left -= 1
        if left > stop && out.length < most then
          forced(parts, m0).foreach { m =>
            if parts.forall(truth(_, m) != Some(false)) then
              all.find(!m.contains(_)) match
                case None =>
                  val e = remainders(m)
                  if parts.forall(truth(_, e).contains(true)) && !out.exists(o => all.forall(v => o(v) == e(v))) then
                    out :+= e
                case Some(_) =>
                  // the unknown in the most formulas next
                  val v = all.filterNot(m.contains).maxBy(v => parts.count(_.free.contains(v)))
                  values(size, integers(v)).takeWhile(_ => left > stop && out.length < most).foreach(x =>
                    go(m.updated(v, x))
                  )
          }
      go(Map.empty)
    out

  private def values(size: Int, integer: Boolean): Iterator[Rat] =
    val whole = Iterator(0) ++ Iterator.from(1).takeWhile(_ <= size).flatMap(i => Iterator(i, -i))
    if integer then whole.map(i => Rat(i))
    else
      whole.map(i => Rat(i)) ++ Iterator.from(1).takeWhile(_ <= size).flatMap(i =>
        Iterator(Rat(2 * i - 1, 2), Rat(1 - 2 * i, 2))
      )

  /** the names made for remainders, for the largest and smallest: computed, once what they are of is known */
  private def remainders(m: Values): Values = defined.foldLeft(m) {
    case (m, p: Statement.Pick) =>
      val vs = p.of.flatMap(value(_, m))
      if vs.length < p.of.length then m
      else m.updated(p.value, vs.reduce((a, b) => if (a.compare(b) > 0) == p.most then a else b))
    case (m, x: Statement.Mod) => value(x.of, m) match
      case Some(v) if v.whole =>
        val r = v.n.mod(x.by)
        m.updated(x.rest, Rat(r)).updated(x.times, Rat((v.n - r) / x.by))
      case _ => m
  }

  /** what the equations give, one unknown at a time; none: an equation cannot hold (no integer) */
  private def forced(parts: List[Formula], start: Values): Option[Values] =
    var m = remainders(start)
    var going = true
    while going do
      going = false
      val it = parts.iterator
      while !going && it.hasNext do
        it.next() match
          case Eq(a, b) =>
            val open = (a.free ++ b.free).filterNot(m.contains)
            if open.size == 1 then
              val v = open.head
              def at(x: Rat) = { val n = m.updated(v, x); for p <- value(a, n); q <- value(b, n) yield p - q }
              (at(Rat.zero), at(Rat.one), at(Rat(2))) match
                case (Some(f0), Some(f1), Some(f2)) if f2 - f1 == f1 - f0 && f1 != f0 =>
                  val x = Rat.zero - f0 / (f1 - f0)
                  if integers(v) && !x.whole then return None
                  m = remainders(m.updated(v, x))
                  going = true
                case _ => ()
          case _ => ()
    Some(m)
