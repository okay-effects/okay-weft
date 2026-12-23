package weft.graph.loop

import scala.compiletime.{constValue, erasedValue, summonFrom, summonInline}
import scala.deriving.Mirror

/** A TYPE AND ITS VALUES, DERIVED (specs/loop.md §3.2): `Typed[A]` says what type tree (`Ty`) a Scala type is, and moves a value
 * of it to and from the value tree (`Val`). It is derived from the case classes and enums themselves (Scala 3 `Mirror`), so a
 * class of problems is written ONCE, as a Scala type; its grammar, template, JSON wire form and the list of what the prose must
 * say are folds over the tree (`ModelGrammar`, `Folds`), never written per class. */
trait Typed[A]:
  def ty: Ty
  def toVal(a: A): Val
  /** a value of the type from its value tree, or `Bad` at `path` */
  def fromVal(v: Val, path: String): A

object Typed:
  private def bad(msg: String): Nothing = throw Bad(msg)
  def apply[A](using t: Typed[A]): Typed[A] = t

  /** `GridPaths` is `grid-paths`: how a class is named in a model */
  def kebab(s: String): String = s.replaceAll("([a-z0-9])([A-Z])", "$1-$2").toLowerCase

  private def atom[A](t: Ty)(to: A => Val)(from: PartialFunction[Val, A]): Typed[A] = new Typed[A]:
    def ty = t
    def toVal(a: A) = to(a)
    def fromVal(v: Val, path: String) = from.applyOrElse(v, (x: Val) => bad(s"$path: expected ${t.name}, found ${x.show}"))

  given Typed[Int] = atom[Int](Ty.Int)(i => Val.VInt(BigInt(i))) { case Val.VInt(n) if n.isValidInt => n.toInt }
  given Typed[Long] = atom[Long](Ty.Int)(i => Val.VInt(BigInt(i))) { case Val.VInt(n) if n.isValidLong => n.toLong }
  given Typed[BigInt] = atom[BigInt](Ty.Int)(Val.VInt(_)) { case Val.VInt(n) => n }
  given Typed[Double] = atom[Double](Ty.Dec)(d => Val.dec(d)) { case v if v.number.nonEmpty => v.toDouble.get }
  given Typed[Boolean] = atom[Boolean](Ty.Bool)(Val.VBool(_)) { case Val.VBool(b) => b }
  given Typed[String] = atom[String](Ty.Text)(Val.VText(_)) { case Val.VText(s) => s }
  given Typed[Q] = atom[Q](Ty.Qty(None))(Val.VQty(_)) { case Val.VQty(q) => q }

  given Typed[java.time.LocalDate] = atom[java.time.LocalDate](Ty.Date)(Val.VDate(_)) { case Val.VDate(d) => d }
  given Typed[Addr] = atom[Addr](Ty.Ip)(a => Val.VIp(a.bits)) { case Val.VIp(n) => Addr(n) }

  /** an atomic type named as data (a column's type, the type an answer is asked in) */
  given Typed[Ty] = atom[Ty](Ty.Enum(Ty.named.keys.toList.sorted))(t => Val.VEnum(t.name)) {
    case Val.VEnum(n) if Ty.named.contains(n) => Ty.named(n) }

  /** a value of any atomic type, with its type named: {"t":"Frac","v":"9/16"} */
  given Typed[Val] = new Typed[Val]:
    def ty = Ty.Variant("t", Ty.named.toList.sortBy(_._1).map((n, t) => n -> Ty.Record(List("v" -> t))))
    def toVal(v: Val) = Val.VCase(Val.tyOf(v).name, List("v" -> v))
    def fromVal(v: Val, path: String) = v match
      case Val.VCase(_, List((_, x))) => x
      case other => bad(s"$path: expected a typed value, found ${other.show}")

  given [A](using a: Typed[A]): Typed[List[A]] = listOf(a)
  given [A](using a: Typed[A]): Typed[Option[A]] = optionOf(a)

  def listOf[A](a: Typed[A]): Typed[List[A]] = new Typed[List[A]]:
    def ty = Ty.Many(a.ty)
    def toVal(xs: List[A]) = Val.VList(xs.map(a.toVal))
    def fromVal(v: Val, path: String) = v match
      case Val.VList(xs) => xs.zipWithIndex.map((x, i) => a.fromVal(x, s"$path[$i]"))
      case other => bad(s"$path: expected a list, found ${other.show}")

  def optionOf[A](a: Typed[A]): Typed[Option[A]] = new Typed[Option[A]]:
    def ty = Ty.Optional(a.ty)
    def toVal(x: Option[A]) = Val.VOpt(x.map(a.toVal))
    def fromVal(v: Val, path: String) = v match
      case Val.VOpt(x) => x.map(a.fromVal(_, path))
      case other => bad(s"$path: expected an optional, found ${other.show}")

  // ---- derivation ---------------------------------------------------------------------------------------------------

  private inline def labelsOf[T <: Tuple]: List[String] = inline erasedValue[T] match
    case _: EmptyTuple => Nil
    case _: (h *: t) => constValue[h].asInstanceOf[String] :: labelsOf[t]

  /** the instance of a type: its own given, else derived from its shape */
  inline def of[T]: Typed[T] = one[T]
  private inline def one[T]: Typed[T] = inline erasedValue[T] match
    case _: List[a] => listOf[a](one[a]).asInstanceOf[Typed[T]]       // a List is not a sum of :: and Nil
    case _: Option[a] => optionOf[a](one[a]).asInstanceOf[Typed[T]]
    case _ => summonFrom {
      case t: Typed[T] => t
      case m: Mirror.Of[T] => derived[T](using m)
    }

  private inline def instancesOf[T <: Tuple]: List[Typed[?]] = inline erasedValue[T] match
    case _: EmptyTuple => Nil
    case _: (h *: t) => one[h] :: instancesOf[t]

  inline def derived[A](using m: Mirror.Of[A]): Typed[A] = inline m match
    case p: Mirror.ProductOf[A] => product[A](p, labelsOf[p.MirroredElemLabels], instancesOf[p.MirroredElemTypes])
    case s: Mirror.SumOf[A] => sum[A](s, "t", identity, labelsOf[s.MirroredElemLabels], instancesOf[s.MirroredElemTypes])

  /** a sum whose cases are named under `key` and by `tag` (the problem classes: `{"class":"grid-paths",...}`) */
  inline def deriveSum[A](key: String, tag: String => String)(using s: Mirror.SumOf[A]): Typed[A] =
    sum[A](s, key, tag, labelsOf[s.MirroredElemLabels], instancesOf[s.MirroredElemTypes])

  private def at(path: String, k: String) = if path.isEmpty then k else s"$path.$k"

  def product[A](m: Mirror.ProductOf[A], labels: List[String], insts: List[Typed[?]]): Typed[A] = new Typed[A]:
    lazy val ty = Ty.Record(labels.zip(insts.map(_.ty)))
    def toVal(a: A) = Val.VRec(labels.zip(a.asInstanceOf[Product].productIterator.toList.zip(insts)).map {
      case (l, (x, i)) => l -> i.asInstanceOf[Typed[Any]].toVal(x) })
    def fromVal(v: Val, path: String) = v match
      case Val.VRec(fs) =>
        val xs = labels.zip(insts).map { (l, i) =>
          val x = fs.find(_._1 == l).map(_._2).getOrElse(bad(s"${at(path, l)}: missing"))
          i.asInstanceOf[Typed[Any]].fromVal(x, at(path, l)).asInstanceOf[Object] }
        m.fromProduct(Tuple.fromArray(xs.toArray))
      case other => bad(s"$path: expected a record, found ${other.show}")

  def sum[A](m: Mirror.SumOf[A], key: String, tag: String => String, labels: List[String], insts: List[Typed[?]]): Typed[A] =
    val tags = labels.map(tag)
    val nullary = insts.forall(_.ty == Ty.Record(Nil))
    new Typed[A]:
      lazy val ty =
        if nullary then Ty.Enum(tags)
        else Ty.Variant(key, tags.zip(insts).map((t, i) => t -> (i.ty match
          case r: Ty.Record => r
          case other => Ty.Record(List("v" -> other)))))
      def toVal(a: A) =
        val ord = m.ordinal(a)
        if nullary then Val.VEnum(tags(ord))
        else insts(ord).asInstanceOf[Typed[Any]].toVal(a) match
          case Val.VRec(fs) => Val.VCase(tags(ord), fs)
          case other => Val.VCase(tags(ord), List("v" -> other))
      def fromVal(v: Val, path: String) =
        def case_(t: String, fs: List[(String, Val)]) =
          val i = tags.indexOf(t)
          if i < 0 then bad(s"$path: '$t' is none of ${tags.mkString(", ")}")
          insts(i).fromVal(Val.VRec(fs), path).asInstanceOf[A]
        v match
          case Val.VEnum(t) => case_(t, Nil)
          case Val.VCase(t, fs) => case_(t, fs)
          case other => bad(s"$path: expected one of ${tags.mkString(", ")}, found ${other.show}")
