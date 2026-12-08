package weft

/** A dimension of a shape: a number, a name, a sum or a product (SPEC §2). It is kept as a polynomial with integer
 * coefficients over names, so two dimensions are equal exactly when their normal forms are: `S + 1` is not `S`,
 * `H * D` is `D * H`, `2 * (S + 1)` is `2 * S + 2`. */
final class Dim private (private val terms: Map[List[String], Long]):
  def +(o: Dim): Dim = Dim.make(terms.foldLeft(o.terms)((m, kv) => m.updated(kv._1, m.getOrElse(kv._1, 0L) + kv._2)))
  def *(o: Dim): Dim =
    Dim.make(
      (for (a, x) <- terms.toList; (b, y) <- o.terms.toList yield ((a ++ b).sorted, x * y))
        .foldLeft(Map.empty[List[String], Long])((m, kv) => m.updated(kv._1, m.getOrElse(kv._1, 0L) + kv._2)))

  /** the number, when no name is left */
  def value: Option[Long] =
    if terms.isEmpty then Some(0L) else if terms.keySet == Set(Nil) then terms.get(Nil) else None

  /** names replaced by numbers where given */
  def bind(env: Map[String, Long]): Dim =
    terms.foldLeft(Dim.lit(0)) { case (acc, (vars, c)) =>
      acc + vars.foldLeft(Dim.lit(c))((d, v) => d * env.get(v).map(Dim.lit).getOrElse(Dim.named(v))) }

  override def equals(o: Any): Boolean = o match
    case d: Dim => d.terms == terms
    case _ => false
  override def hashCode: Int = terms.hashCode
  override def toString: String =
    if terms.isEmpty then "0"
    else terms.toList.sortBy((v, _) => (-v.length, v.mkString)).map { (v, c) =>
      if v.isEmpty then c.toString else if c == 1 then v.mkString("*") else s"$c*${v.mkString("*")}" }.mkString(" + ")

object Dim:
  private def make(m: Map[List[String], Long]): Dim = new Dim(m.filter(_._2 != 0L))
  def lit(n: Long): Dim = make(Map(Nil -> n))
  def named(name: String): Dim = make(Map(List(name) -> 1L))
  given Conversion[Int, Dim] = n => lit(n.toLong)

/** a shape: its dimensions, outermost first */
final case class Shape(dims: List[Dim]):
  def rank: Int = dims.length
  def concrete: Option[List[Long]] =
    dims.foldRight(Option(List.empty[Long]))((d, acc) => for v <- d.value; r <- acc yield v :: r)
  def bind(env: Map[String, Long]): Shape = Shape(dims.map(_.bind(env)))
  override def toString: String = dims.mkString("[", " x ", "]")

object Shape:
  def apply(d: Dim*): Shape = new Shape(d.toList)
