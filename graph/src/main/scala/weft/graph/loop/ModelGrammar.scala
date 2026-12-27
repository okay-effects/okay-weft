package weft.graph.loop

import weft.graph.GrammarMode

/** THE GRAMMAR OF A TYPE (specs/loop.md §3.2): the model of a task is written as compact JSON under a grammar made by a fold
 * over its type tree (`Ty`), so a text that is not a value of the type cannot be produced. Compact: no spaces but before a
 * list's first item (`G.broken`), fields in the type's order, a sum is an object whose first field names its case
 * (`{"class":"reaction",...}`).
 *
 * The grammar is a regular language walked by derivatives (`G`): a character is possible while the derivative is not
 * `Fail`; the text may end where the derivative is nullable. */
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
    private var n = -1   // nullable, once (a long sequence asks it at every step)
    def nullable = { if n < 0 then n = if a.nullable && b.nullable then 1 else 0; n == 1 }
    // a step that changes nothing (a character inside a string, a digit inside a number) gives the SAME grammar back,
    // so a walk of the vocabulary through a long string allocates nothing (okay-mlx `PlanPort`)
    def d(c: Char): G =
      val a2 = a.d(c)
      val left = if a2 eq a then this else seq(a2, b)
      if a.nullable then alt(left, b.d(c)) else left
  final case class Alt(a: G, b: G) extends G:
    private var n = -1
    def nullable = { if n < 0 then n = if a.nullable || b.nullable then 1 else 0; n == 1 }
    def d(c: Char): G =
      val a2 = a.d(c); val b2 = b.d(c)
      if (a2 eq a) && (b2 eq b) then this else alt(a2, b2)
  final case class Rep(g: G) extends G:
    def nullable = true
    def d(c: Char): G = seq(g.d(c), this)

  /** BIND, the monad's bind for a grammar: the text `g` matches is kept (`acc`, its characters last first, shared by
   * the ways that share a prefix), and where `g` may end, the grammar of what follows is made from that text,
   * `k(text)` (a dependent type: a table's rows by its columns). Where `g` may end and also go on, both are followed:
   * a derivative is a set of ways. */
  final class Bind(g: G, acc: List[Char], k: String => G) extends G:
    private lazy val after: G = k(acc.reverse.mkString)
    def nullable = g.nullable && after.nullable
    def d(c: Char): G = alt(bind(g.d(c), c :: acc, k), if g.nullable then after.d(c) else Fail)
  def bind(g: G, acc: List[Char], k: String => G): G = if g == Fail then Fail else Bind(g, acc, k)

  /** whether `g` matches the whole of `text` */
  def matches(g: G, text: String): Boolean =
    val end = text.foldLeft(g)((h, c) => if h == Fail then Fail else h.d(c))
    end != Fail && end.nullable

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

  /** THE FOLD OF A FORM (okay-simple's `Form`, a text's shape as data) into a grammar */
  def ofForm(f: okay.effects.shape.Form): G =
    import okay.effects.shape.Form as F
    f match
      case F.Lit(t) => Lit(t)
      case F.Chars(rs) => Cls(c => rs.exists((a, b) => c >= a && c <= b))
      case F.Seq(ps) => seqs(ps.map(ofForm))
      case F.Alt(os) => alts(os.map(ofForm))
      case F.Rep(of, min, max) =>
        val g = ofForm(of)
        val tail = max match
          case None => Rep(g)
          case Some(m) => (0 until (m - min)).foldRight(Eps: G)((_, rest) => alt(Eps, seq(g, rest)))
        seqs(List.fill(min)(g)) match
          case Eps => tail
          case head => seq(head, tail)

  private val digit = Cls(c => c >= '0' && c <= '9')
  private val digits = seq(digit, Rep(digit))
  private val int = seq(alt(Lit("-"), Eps), digits)
  private val num = seq(int, alt(seq(Lit("."), digits), Eps))
  // a string: no bare quote, backslash or control character; an escape (\" \\ \n ...) writes one
  private val plain = Cls(c => c != '"' && c != '\\' && c >= ' ')
  private val escape = seq(Lit("\\"), Cls(c => "\"\\/bfnrt".contains(c)))
  private val str = seqs(List(Lit("\""), Rep(alt(plain, escape)), Lit("\"")))
  private def q(g: G): G = seqs(List(Lit("\""), g, Lit("\"")))
  /** WHITE SPACE BEFORE A LIST'S FIRST ITEM: a line break with its indent, or a space; bounded, so it cannot go on for
   * ever. A model that breaks its JSON into lines says "there are items" by a break after `[`; with the break refused,
   * the likeliest text left may be `]`, an empty list it did not mean. After white space an item must come */
  private val broken: G =
    def upTo(n: Int): G = (0 until n).foldRight(Eps: G)((_, rest) => alt(Eps, seq(Lit(" "), rest)))
    alt(seq(Lit("\n"), upTo(16)), upTo(2))
  /** the grammar of an atomic type's physical text: only a text the type can read is written (the value is still read,
   * and refused with a reason, by `Ty.read`) */
  def of(ty: Ty): G = ty match
    case Ty.Bool => alt(Lit("true"), Lit("false"))
    case Ty.Int => int
    case Ty.Dec => num
    case t if Ty.form(t).isDefined => q(ofForm(Ty.form(t).get))
    case Ty.Text => str
    case Ty.Enum(os) => alts(os.map(o => Lit("\"" + o + "\"")))
    case Ty.Many(i) =>
      val g = of(i)
      // no item can be written (an enum of nothing): the empty list alone, or white space would lead nowhere
      if g == Fail then Lit("[]")
      else seqs(List(Lit("["), alt(Lit("]"), seqs(List(broken, g, Rep(seq(Lit(","), g)), Lit("]"))))))
    case Ty.Optional(i) => alt(Lit("null"), of(i))
    case Ty.Record(fs) => record("{", fs, first = true, Nil)
    case Ty.Variant(key, cs) =>
      alts(cs.map((name, r) => record("{\"" + key + "\":\"" + name + "\"", r.fields, first = false, Nil)))
    case Ty.Tuple(ts) =>
      if ts.isEmpty then Lit("[]")
      else
        val items = ts.zipWithIndex.flatMap((t, i) => List(Lit(if i == 0 then "" else ","), of(t)))
        seqs(Lit("[") :: items ::: List(Lit("]")))
    case Ty.Dep(_) => Fail   // a dependent type is a field's, read in its record (`record`)

  /** a record's fields, `open` written before them; a field of a dependent type (`Ty.Dep`) is BOUND: the text of the
   * fields before it is read as their values (`done`, the values of earlier chunks), its family resolved on them, and
   * the grammar goes on with the resolved type */
  private def record(open: String, fs: List[(String, Ty)], first: Boolean, done: List[(String, Val)]): G =
    val (plain, dep) = fs.span(f => !f._2.isInstanceOf[Ty.Dep])
    dep match
      case (k, Ty.Dep(fam)) :: more =>
        bind(seq(Lit(open), fields(plain, first)), Nil, text =>
          val body = text.stripPrefix("{").stripPrefix(",")
          val json = okay.effects.json.Json.fromText("{" + body + "}")
          scala.util.Try(Wire.fromJson(Ty.Record(plain), json, "")).toOption
            .collect { case Val.VRec(vs) => done ++ vs }
            .flatMap(all => fam.resolve(Val.VRec(all)).toOption
              .map(t => record("", (k, t) :: more, first && plain.isEmpty, all)))
            .getOrElse(Fail))
      case _ => seqs(List(Lit(open), fields(plain, first), Lit("}")))

  private def fields(fs: List[(String, Ty)], first: Boolean): G =
    seqs(fs.zipWithIndex.map { case ((k, t), i) =>
      seqs(List(Lit(if first && i == 0 then "" else ","), Lit("\"" + k + "\":"), of(t))) })

/** the mode of the gateway's decode port over a schema: the text must be one value of it, and may end only when whole */
final class SchemaMode(val g: G) extends GrammarMode:
  def next(c: Char): Option[GrammarMode] = g.d(c) match
    case G.Fail => None
    case h => Some(if h eq g then this else SchemaMode(h))
  override def done: Boolean = g.nullable

object SchemaMode:
  def start(ty: Ty): SchemaMode = SchemaMode(G.of(ty))

