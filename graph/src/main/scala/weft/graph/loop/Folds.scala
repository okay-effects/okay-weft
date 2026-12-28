package weft.graph.loop

import okay.calc.Rational
import okay.effects.json.Json
import Json.{obj, str}

/** THE INTERPRETATIONS OF THE TYPE TREE (specs/loop.md §3.2): each is one fold over `Ty` (and `Val`), written once for every
 * class: the JSON wire form, the template a writer sees, and what the prose must have said. The grammar is the fold in
 * `ModelGrammar.scala`. */
final class Bad(msg: String) extends RuntimeException(msg, null, false, false)

/** THE WIRE: a value as JSON by its type, and back. Numbers, booleans and lists are JSON's own; every other atomic type is a
 * string in its physical form; a sum is an object that names its case first. A text that is not a value of the type is refused
 * with its place and the reason. */
object Wire:
  private def bad(msg: String): Nothing = throw Bad(msg)

  def toJson(ty: Ty, v: Val): Json = (ty, v) match
    case (Ty.Bool, Val.VBool(b)) => Json.bool(b)
    case (Ty.Int, Val.VInt(n)) => Json.Num(BigDecimal(n))
    case (Ty.Dec, Val.VDec(r)) => Json.Num(r.toBigDecimal)
    case (s: Ty.Several, _) => toJson(Ty.listed(s), v)
    case (Ty.Many(i), Val.VList(xs)) => Json.Arr(xs.map(toJson(i, _)).toVector)
    case (Ty.Optional(i), Val.VOpt(x)) => x.fold(Json.Null: Json)(toJson(i, _))
    case (Ty.Record(fs0), Val.VRec(vs)) =>
      val fs = Dep.resolve(fs0, v).fold(e => bad(e), identity)
      Json.Obj(fs.map((k, t) => k -> toJson(t, vs.find(_._1 == k).map(_._2).getOrElse(Val.VOpt(None)))).toVector)
    case (Ty.Variant(key, cs), Val.VCase(tag, vs)) =>
      val r = cs.find(_._1 == tag).map(_._2).getOrElse(bad(s"no case '$tag'"))
      val fs = Dep.resolve(r.fields, v).fold(e => bad(e), identity)
      val body = fs.map((k, t) => k -> toJson(t, vs.find(_._1 == k).map(_._2).getOrElse(Val.VOpt(None))))
      Json.Obj((key -> str(tag)) +: body.toVector)
    case (Ty.Tuple(ts), Val.VList(xs)) => Json.Arr(ts.zip(xs).map(toJson).toVector)
    case _ => str(v.show)

  def fromJson(ty: Ty, j: Json, path: String): Val =
    def at(k: String) = if path.isEmpty then k else s"$path.$k"
    def text: String = j match { case Json.Str(s) => s; case other => bad(s"$path: expected text, found ${Json.kind(other)}") }
    ty match
      case Ty.Bool => j match { case Json.Bool(b) => Val.VBool(b); case _ => atomic(Ty.Bool, text, path) }
      case Ty.Int => j match
        case Json.Num(n) if n.isWhole => Val.VInt(n.toBigInt)
        case Json.Num(n) => bad(s"$path: $n is not an integer")
        case _ => atomic(Ty.Int, text, path)
      case Ty.Dec => j match { case Json.Num(n) => Val.VDec(Rational.of(n)); case _ => atomic(Ty.Dec, text, path) }
      case Ty.Text => Val.VText(text)
      case Ty.Enum(os) => val t = text; if os.contains(t) then Val.VEnum(t) else bad(s"$path: '$t' is none of ${os.mkString(", ")}")
      case a if a.atomic => atomic(a, text, path)
      case s: Ty.Several => fromJson(Ty.listed(s), j, path)
      case Ty.Many(i) => j match
        case Json.Arr(xs) => Val.VList(xs.toList.zipWithIndex.map((x, n) => fromJson(i, x, s"$path[$n]")))
        case other => bad(s"$path: expected a list, found ${Json.kind(other)}")
      case Ty.Optional(i) => j match { case Json.Null => Val.VOpt(None); case _ => Val.VOpt(Some(fromJson(i, j, path))) }
      case Ty.Record(fs) => Val.VRec(fieldsOf(fs, j, path))
      case Ty.Tuple(ts) => j match
        case Json.Arr(xs) if xs.size == ts.size =>
          Val.VList(ts.zip(xs).zipWithIndex.map { case ((t, x), n) => fromJson(t, x, s"$path[$n]") })
        case Json.Arr(xs) => bad(s"$path: ${xs.size} items, the tuple has ${ts.size}")
        case other => bad(s"$path: expected a list, found ${Json.kind(other)}")
      case Ty.Variant(key, cs) =>
        val tag = j.field(key).collect { case Json.Str(s) => s }.getOrElse(bad(s"${at(key)}: missing, the case is named here"))
        val r = cs.find(_._1 == tag).map(_._2).getOrElse(bad(s"${at(key)}: '$tag' is none of ${cs.map(_._1).mkString(", ")}"))
        Val.VCase(tag, fieldsOf(r.fields, j, path))
      case other => bad(s"$path: ${other.name} cannot be read")

  private def atomic(ty: Ty, text: String, path: String): Val = Ty.read(ty, text).fold(e => bad(s"$path: $e"), identity)

  /** a record's fields in order; a field of a dependent type is read by the type its family gives on the fields
   * read before it */
  private def fieldsOf(fs: List[(String, Ty)], j: Json, path: String): List[(String, Val)] =
    fs.foldLeft(List.empty[(String, Val)]) { case (done, (k, t0)) =>
      val at = if path.isEmpty then k else s"$path.$k"
      val t = t0 match
        case Ty.Dep(f) => f.resolve(Val.VRec(done)).fold(e => bad(s"$at: $e"), identity)
        case other => other
      done :+ (j.field(k) match
        case Some(x) => k -> fromJson(t, x, at)
        case None => t match
          case Ty.Optional(_) => k -> Val.VOpt(None)
          case _ => bad(s"$at: missing")) }

/** THE TEMPLATE a writer follows when no grammar enforces the type */
object Doc:
  def describe(ty: Ty): String = ty match
    case Ty.Bool => "true|false"
    case Ty.Int => "0"
    case Ty.Dec => "0.0"
    case Ty.Text => "\"text\""
    case Ty.Enum(os) => os.map(o => "\"" + o + "\"").mkString("|")
    case s: Ty.Several => describe(Ty.listed(s))
    case Ty.Many(i) => "[" + describe(i) + ", ...]"
    case Ty.Optional(i) => describe(i) + "|null"
    case Ty.Record(fs) => "{" + fs.map((k, t) => "\"" + k + "\":" + describe(t)).mkString(",") + "}"
    case Ty.Variant(key, cs) => cs.map((n, r) =>
      "{\"" + key + "\":\"" + n + "\"" + r.fields.map((k, t) => ",\"" + k + "\":" + describe(t)).mkString + "}").mkString("\n")
    case Ty.Tuple(ts) => ts.map(describe).mkString("[", ",", "]")
    case Ty.Dep(f) => f.describe
    case a => "\"<" + a.name + ">\""

/** WHAT THE PROSE MUST HAVE SAID: the numbers and names a value holds, by path, except the parts that are the model's own
 * words (the question, the dropped values, the explanations) */
object Mentions:
  /** fields that are the model's words, not the prose's */
  val meta: Set[String] = Set("ask", "unused", "words")

  def of(v: Val): List[Mention] = go(v, "")

  /** a field the prose need not say: the model's own words, and a NAME as text — the label the writer gives a fact or
   * an item ("source voltage", "R1"), mostly not in the prose; the values are what must be (specs/loop.md §4) */
  private def free(f: (String, Val)): Boolean = meta(f._1) || (f._1 == "name" && f._2.isInstanceOf[Val.VText])

  private def go(v: Val, path: String): List[Mention] =
    def at(k: String) = if path.isEmpty then k else s"$path.$k"
    v match
      case Val.VText(s) => List(Mention.Name(path, s))
      case Val.VInt(_) | Val.VFrac(_) | Val.VPct(_) | Val.VDec(_) | Val.VIp(_) | Val.VCidr(_, _) | Val.VDate(_) | Val.VQty(_) =>
        List(Mention.Number(path, v.show))
      case Val.VBool(_) | Val.VEnum(_) => Nil
      case Val.VList(xs) =>
        val size = if xs.nonEmpty && xs.forall(_.isInstanceOf[Val.VText]) then List(Mention.Number(s"$path.size", xs.size.toString)) else Nil
        size ++ xs.zipWithIndex.flatMap((x, i) => go(x, s"$path[$i]"))
      case Val.VOpt(x) => x.toList.flatMap(go(_, path))
      case Val.VRec(fs) => fs.filterNot(free).flatMap((k, x) => go(x, at(k)))
      case Val.VCase(_, fs) => fs.filterNot(free).flatMap((k, x) => go(x, at(k)))
