package weft.graph.loop

import weft.graph.GrammarMode

/** A SCHEMA OF JSON AND ITS GRAMMAR (specs/loop.md §3): the model of a task is written as compact JSON under a grammar
 * made from the schema, so a text that is not a model of the schema cannot be produced. Compact: no spaces, fields in the
 * schema's order, a union is an object whose first field names its variant (`{"class":"reaction",...}`).
 *
 * The grammar is a regular language walked by derivatives (`G`): a character is possible while the derivative is not
 * `Fail`; the text may end where the derivative is nullable. */
enum Sch:
  case Str, Int, Num, Bool
  case Enum(options: List[String])
  /** a value of an atomic type, written as its physical text in a JSON string ("9/16", "2%", "10.0.0.1", "2026-12-18") */
  case Atom(ty: Ty)
  case Many(item: Sch)
  case Opt(item: Sch)
  case Obj(fields: List[(String, Sch)])
  /** a union: `{"<key>":"<variant>", ...the variant's fields}` */
  case Union(key: String, variants: List[(String, Sch.Obj)])

object Sch:
  def obj(fields: (String, Sch)*): Obj = Obj(fields.toList)

/** a regular grammar by derivatives */
sealed trait G:
  def nullable: Boolean
  def d(c: Char): G

object G:
  case object Fail extends G { def nullable = false; def d(c: Char): G = Fail }
  case object Eps extends G { def nullable = true; def d(c: Char): G = Fail }
  final case class Lit(s: String) extends G:
    def nullable = s.isEmpty
    def d(c: Char): G = if s.nonEmpty && s.head == c then (if s.length == 1 then Eps else Lit(s.tail)) else Fail
  final case class Cls(ok: Char => Boolean) extends G:
    def nullable = false
    def d(c: Char): G = if ok(c) then Eps else Fail
  final case class Seq(a: G, b: G) extends G:
    def nullable = a.nullable && b.nullable
    def d(c: Char): G = alt(seq(a.d(c), b), if a.nullable then b.d(c) else Fail)
  final case class Alt(a: G, b: G) extends G:
    def nullable = a.nullable || b.nullable
    def d(c: Char): G = alt(a.d(c), b.d(c))
  final case class Rep(g: G) extends G:
    def nullable = true
    def d(c: Char): G = seq(g.d(c), this)

  def seq(a: G, b: G): G = (a, b) match
    case (Fail, _) | (_, Fail) => Fail
    case (Eps, x) => x
    case (x, Eps) => x
    case _ => Seq(a, b)
  def alt(a: G, b: G): G = (a, b) match
    case (Fail, x) => x
    case (x, Fail) => x
    case _ if a == b => a
    case _ => Alt(a, b)
  def seqs(gs: List[G]): G = gs.foldRight(Eps: G)(seq)
  def alts(gs: List[G]): G = gs.foldLeft(Fail: G)(alt)

  private val digit = Cls(c => c >= '0' && c <= '9')
  private val digits = seq(digit, Rep(digit))
  private val int = seq(alt(Lit("-"), Eps), digits)
  private val num = seq(int, alt(seq(Lit("."), digits), Eps))
  // a string: no quote, backslash or control character
  private val str = seqs(List(Lit("\""), Rep(Cls(c => c != '"' && c != '\\' && c >= ' ')), Lit("\"")))

  private def q(g: G): G = seqs(List(Lit("\""), g, Lit("\"")))
  private val octet = seq(digit, seq(alt(digit, Eps), alt(digit, Eps)))
  private val ip = seqs(List(octet, Lit("."), octet, Lit("."), octet, Lit("."), octet))
  private val d4 = seqs(List(digit, digit, digit, digit))
  private val d2 = seq(digit, alt(digit, Eps))
  /** the grammar of an atomic type's physical text: only a text the type can read is written (the value is still read,
   * and refused with a reason, by `Ty.read`) */
  def atom(ty: Ty): G = ty match
    case Ty.Int => q(int)
    case Ty.Dec => q(num)
    case Ty.Frac => q(seq(num, alt(seq(Lit("/"), digits), Eps)))
    case Ty.Pct => q(seq(num, Lit("%")))
    case Ty.Ip => q(ip)
    case Ty.Cidr => q(seqs(List(ip, Lit("/"), d2)))
    case Ty.Date => q(alt(seqs(List(d4, Lit("-"), d2, Lit("-"), d2)), seqs(List(d2, Lit("."), d2, Lit("."), d4))))
    case Ty.Bool => alt(Lit("\"true\""), Lit("\"false\""))
    case _ => str   // text, a quantity: free text, read afterwards

  def of(s: Sch): G = s match
    case Sch.Str => str
    case Sch.Int => int
    case Sch.Num => num
    case Sch.Bool => alt(Lit("true"), Lit("false"))
    case Sch.Enum(os) => alts(os.map(o => Lit("\"" + o + "\"")))
    case Sch.Atom(ty) => atom(ty)
    case Sch.Many(i) =>
      val g = of(i)
      seqs(List(Lit("["), alt(Lit("]"), seqs(List(g, Rep(seq(Lit(","), g)), Lit("]"))))))
    case Sch.Opt(i) => alt(Lit("null"), of(i))
    case o: Sch.Obj => seqs(List(Lit("{"), fields(o.fields, first = true), Lit("}")))
    case Sch.Union(key, vs) =>
      alts(vs.map((name, o) => seqs(List(Lit("{\"" + key + "\":\"" + name + "\""), fields(o.fields, first = false), Lit("}")))))

  private def fields(fs: List[(String, Sch)], first: Boolean): G =
    seqs(fs.zipWithIndex.map { case ((k, s), i) =>
      seqs(List(Lit(if first && i == 0 then "" else ","), Lit("\"" + k + "\":"), of(s))) })

/** the mode of the gateway's decode port over a schema: the text must be one value of it, and may end only when whole */
final class SchemaMode(val g: G) extends GrammarMode:
  def next(c: Char): Option[GrammarMode] = g.d(c) match
    case G.Fail => None
    case h => Some(SchemaMode(h))
  override def done: Boolean = g.nullable

object SchemaMode:
  def start(s: Sch): SchemaMode = SchemaMode(G.of(s))

object SchDoc:
  /** a schema as a JSON-shaped template a writer can follow when no grammar enforces it */
  def describe(s: Sch): String = s match
    case Sch.Str => "\"text\""
    case Sch.Int => "0"
    case Sch.Num => "0.0"
    case Sch.Bool => "true|false"
    case Sch.Enum(os) => os.map(o => "\"" + o + "\"").mkString("|")
    case Sch.Atom(ty) => "\"<" + ty.name + ">\""
    case Sch.Many(i) => "[" + describe(i) + ", ...]"
    case Sch.Opt(i) => describe(i) + "|null"
    case o: Sch.Obj => "{" + o.fields.map((k, v) => "\"" + k + "\":" + describe(v)).mkString(",") + "}"
    case Sch.Union(key, vs) => vs.map((n, o) =>
      "{\"" + key + "\":\"" + n + "\"" + o.fields.map((k, v) => ",\"" + k + "\":" + describe(v)).mkString + "}").mkString("\n")
