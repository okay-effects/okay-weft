package weft.graph.loop

import okay.effects.shape.Form

import okay.calc.{Dim, Rational}
import java.time.LocalDate

/** DATA TYPES, as in a programming language (specs/loop.md §3): ATOMIC types (a boolean, an integer, a fraction, a percent,
 * a decimal, an IPv4 address, a CIDR block, a date, a quantity with a dimension, a text) and COMPOSITE types built from
 * them (a list, an optional, a record, a variant). The model, the solvers and the answers all speak these types:
 *  - a type has a PHYSICAL form (the text a writer puts in the JSON: "9/16", "2%", "10.253.49.106", "2026-12-18",
 *    "12 V") and a LOGICAL value (`Val`: a rational, an address as a 32-bit number, a date, a quantity in SI);
 *  - `Ty.read` turns a physical form into the logical value or says why it is not one; `Val.show` is the other way;
 *  - a solver computes with logical values only and never parses text. */
enum Ty:
  case Bool, Int, Frac, Pct, Dec, Text, Ip, Cidr, Date
  /** a quantity; `dim` fixes its dimension when the place needs one (None: any, e.g. a money amount is dimensionless) */
  case Qty(dim: Option[Dim])
  /** one of a fixed set of names (a sum of nullary cases) */
  case Enum(options: scala.List[String])
  case Many(item: Ty)
  /** some of a fixed set of names, each at most once: places to remove. A list to every reader; the grammar knows that a
   * name taken is not taken again */
  case Several(options: scala.List[String])
  case Optional(item: Ty)
  case Record(fields: scala.List[(String, Ty)])
  /** a sum with data: the object names its case under `key`, then holds the case's fields */
  case Variant(key: String, cases: scala.List[(String, Ty.Record)])
  /** a fixed number of values, each of its own type (a JSON array of that length): a table's row */
  case Tuple(items: scala.List[Ty])
  /** a FIELD's type made from the values of the fields before it in its record (a dependent type, Dependent.scala) */
  case Dep(family: Family)

  def atomic: Boolean = this match
    case Many(_) | Several(_) | Optional(_) | Record(_) | Variant(_, _) | Tuple(_) | Dep(_) => false
    case _ => true
  def name: String = this match
    case Qty(Some(_)) => "Qty"
    case Many(i) => s"Many[${i.name}]"
    case Several(_) => "Several"
    case Optional(i) => s"Optional[${i.name}]"
    case Record(_) => "Record"
    case Variant(_, _) => "Variant"
    case Tuple(is) => is.map(_.name).mkString("Tuple[", ",", "]")
    case Dep(_) => "Dep"
    case other => other.toString

object Ty:
  /** `Several` as the list it is to whoever does not write under a grammar */
  def listed(s: Several): Many = Many(Enum(s.options))
  /** the atomic types a writer may name for a value of free type (a fact's value), by name */
  val named: Map[String, Ty] = Map("Bool" -> Bool, "Int" -> Int, "Frac" -> Frac, "Pct" -> Pct, "Dec" -> Dec, "Text" -> Text,
    "Ip" -> Ip, "Cidr" -> Cidr, "Date" -> Date, "Qty" -> Qty(None))

  /** THE PHYSICAL FORM of an atomic type's text, as data (okay-simple's `Form`): the one place the shapes of the texts are
   * written. The grammar, a JSON Schema and a face read it; `read` below is the logical value, and may still refuse */
  def form(ty: Ty): Option[Form] =
    import Form.*
    val num = lit("-").? ~ digits ~ (lit(".") ~ digits).?
    val octet = digit ~ digit.? ~ digit.?
    val ip = octet ~ lit(".") ~ octet ~ lit(".") ~ octet ~ lit(".") ~ octet
    val d2 = digit ~ digit.?
    val d4 = digit.times(4, 4)
    // a unit: letters, digits and / ^ * · ° % µ Ω -; it starts with a letter or ° % µ Ω
    val unitStart = Chars(List(('a', 'z'), ('A', 'Z'), ('°', '°'), ('%', '%'), ('µ', 'µ'), ('μ', 'μ'), ('Ω', 'Ω'), ('Ω', 'Ω')))
    val unitChar = Chars(List(('a', 'z'), ('A', 'Z'), ('0', '9'), ('/', '/'), ('^', '^'), ('*', '*'), ('·', '·'), ('°', '°'),
      ('%', '%'), ('µ', 'µ'), ('μ', 'μ'), ('Ω', 'Ω'), ('Ω', 'Ω'), ('-', '-')))
    ty match
      case Frac => Some(num ~ (lit("/") ~ digits).?)
      case Pct => Some(num ~ lit("%"))
      case Ip => Some(ip)
      case Cidr => Some(ip ~ lit("/") ~ d2)
      case Date => Some((d4 ~ lit("-") ~ d2 ~ lit("-") ~ d2) | (d2 ~ lit(".") ~ d2 ~ lit(".") ~ d4))
      case Qty(_) => Some(num ~ ((lit(" ").? ~ unitStart ~ unitChar.*).?))
      case _ => None

  /** THE PHYSICAL FORM TO THE LOGICAL VALUE of an atomic type */
  def read(ty: Ty, text: String): Either[String, Val] =
    val t = text.trim
    def no(what: String): Either[String, Val] = Left(s"'$t' is not $what")
    ty match
      case Bool => t.toLowerCase match
        case "true" | "yes" => Right(Val.VBool(true))
        case "false" | "no" => Right(Val.VBool(false))
        case _ => no("a boolean (true or false)")
      case Int => scala.util.Try(BigInt(t)).toOption.map(Val.VInt(_)).toRight(s"'$t' is not an integer")
      case Frac =>
        t.split("/", -1) match
          case Array(a, b) if a.trim.nonEmpty && b.trim.nonEmpty =>
            (Rational.parse(a), Rational.parse(b)) match
              case (Some(x), Some(y)) if !y.isZero => Right(Val.VFrac(x / y))
              case _ => no("a fraction (a/b, b not zero)")
          case _ => Rational.parse(t).map(Val.VFrac(_)).toRight(s"'$t' is not a fraction (a/b) or a decimal")
      case Pct =>
        if t.endsWith("%") then Rational.parse(t.dropRight(1)).map(r => Val.VPct(r / Rational(100))).toRight(s"'$t' is not a percent")
        else no("a percent (a number and %)")
      case Dec => Rational.parse(t).map(Val.VDec(_)).toRight(s"'$t' is not a decimal number")
      case Text => Right(Val.VText(text))
      case Ip => Ip4.parse(t).map(Val.VIp(_)).toRight(s"'$t' is not an IPv4 address (four numbers 0-255 with dots)")
      case Cidr =>
        t.split("/", -1) match
          case Array(a, p) => (Ip4.parse(a), p.trim.toIntOption) match
            case (Some(ip), Some(n)) if n >= 0 && n <= 32 => Right(Val.VCidr(ip, n))
            case _ => no("a CIDR block (address/prefix, prefix 0-32)")
          case _ => no("a CIDR block (address/prefix)")
      case Date =>
        val iso = raw"(\d{4})-(\d{1,2})-(\d{1,2})".r
        val dmy = raw"(\d{1,2})\.(\d{1,2})\.(\d{4})".r
        scala.util.Try(t match
          case iso(y, m, d) => LocalDate.of(y.toInt, m.toInt, d.toInt)
          case dmy(d, m, y) => LocalDate.of(y.toInt, m.toInt, d.toInt)
          case _ => throw IllegalArgumentException()).toOption.map(Val.VDate(_)).toRight(s"'$t' is not a date (yyyy-mm-dd)")
      case Qty(dim) => Q.parse(t) match
        case Some(q) if dim.forall(_ == q.dim) => Right(Val.VQty(q))
        case Some(_) => Left(s"'$t' has the wrong dimension")
        case None => Left(s"'$t' is not a number with a unit that is known")
      case other => Left(s"${other.name} is not atomic")

/** an IPv4 address as a 32-bit number */
object Ip4:
  def parse(s: String): Option[Long] =
    s.trim.split("\\.", -1) match
      case Array(a, b, c, d) =>
        val ns = List(a, b, c, d).map(_.toIntOption)
        if ns.forall(_.exists(n => n >= 0 && n <= 255)) && List(a, b, c, d).forall(_.matches("\\d{1,3}")) then
          Some(ns.flatten.foldLeft(0L)((acc, n) => acc * 256 + n))
        else None
      case _ => None
  def show(ip: Long): String = (3 to 0 by -1).map(i => ((ip >> (8 * i)) & 255).toString).mkString(".")
  def mask(prefix: Int): Long = if prefix == 0 then 0L else (0xFFFFFFFFL << (32 - prefix)) & 0xFFFFFFFFL

/** THE LOGICAL VALUES */
enum Val:
  case VBool(b: Boolean)
  case VInt(n: BigInt)
  case VFrac(r: Rational)
  case VPct(r: Rational)           // the fraction: 2% is 1/50
  case VDec(r: Rational)
  case VText(s: String)
  case VIp(address: Long)
  case VCidr(address: Long, prefix: Int)
  case VDate(d: LocalDate)
  case VQty(q: Q)
  case VEnum(tag: String)
  case VList(items: scala.List[Val])
  case VOpt(item: Option[Val])
  case VRec(fields: scala.List[(String, Val)])
  case VCase(tag: String, fields: scala.List[(String, Val)])

  /** the PHYSICAL form: what a writer would put in the JSON */
  def show: String = this match
    case VBool(b) => b.toString
    case VInt(n) => n.toString
    case VFrac(r) => r.toString
    case VPct(r) => (r * Rational(100)).show(12) + "%"
    case VDec(r) => r.show(12)
    case VText(s) => s
    case VIp(a) => Ip4.show(a)
    case VCidr(a, p) => Ip4.show(a) + "/" + p
    case VDate(d) => d.toString
    case VQty(q) => q.text
    case VEnum(t) => t
    case VList(xs) => xs.map(_.show).mkString(", ")
    case VOpt(x) => x.fold("none")(_.show)
    case VRec(fs) => fs.map((k, v) => s"$k=${v.show}").mkString("{", ", ", "}")
    case VCase(t, fs) => t + fs.map((k, v) => s"$k=${v.show}").mkString("(", ", ", ")")
  override def toString: String = show

  /** the number a value is, when it is one: an integer, a fraction, a percent, a decimal, a plain quantity */
  def number: Option[Rational] = this match
    case VInt(n) => Some(Rational(n))
    case VFrac(r) => Some(r)
    case VPct(r) => Some(r)
    case VDec(r) => Some(r)
    case VQty(q) => Some(Rational.of(BigDecimal(q.quantity.value.n) / BigDecimal(q.quantity.value.d)))
    case _ => None
  def toDouble: Option[Double] = number.map(_.toBigDecimal.toDouble)

object Val:
  def int(n: Long): Val = VInt(BigInt(n))
  def dec(b: BigDecimal): Val = VDec(Rational.of(b))
  def dec(d: Double): Val = VDec(Rational.of(BigDecimal(d)))
  def names(ns: scala.List[String]): Val = VList(ns.map(VText(_)))

  /** the type of an atomic value (and Many/Optional of what is inside, as far as it can be told) */
  def tyOf(v: Val): Ty = v match
    case VBool(_) => Ty.Bool; case VInt(_) => Ty.Int; case VFrac(_) => Ty.Frac; case VPct(_) => Ty.Pct; case VDec(_) => Ty.Dec
    case VText(_) => Ty.Text; case VIp(_) => Ty.Ip; case VCidr(_, _) => Ty.Cidr; case VDate(_) => Ty.Date
    case VQty(q) => Ty.Qty(Some(q.dim))
    case VEnum(t) => Ty.Enum(List(t))
    case VList(x :: _) => Ty.Many(tyOf(x))
    case VList(Nil) => Ty.Many(Ty.Text)
    case VOpt(x) => Ty.Optional(x.fold(Ty.Text)(tyOf))
    case VRec(fs) => Ty.Record(fs.map((k, x) => k -> tyOf(x)))
    case VCase(t, fs) => Ty.Variant("t", List(t -> Ty.Record(fs.map((k, x) => k -> tyOf(x)))))

  /** do two values say the same thing, to the relative tolerance of a numeric answer */
  def agree(a: Val, b: Val, relTol: Double = 0.0): Boolean = (a.number, b.number) match
    case (Some(x), Some(y)) =>
      val (dx, dy) = (x.toBigDecimal.toDouble, y.toBigDecimal.toDouble)
      if relTol == 0.0 then x == y else math.abs(dx - dy) <= relTol * math.max(math.abs(dy), 1e-12)
    case _ => a == b
