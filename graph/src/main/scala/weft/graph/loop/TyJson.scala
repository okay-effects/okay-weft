package weft.graph.loop

import okay.calc.Dim
import okay.effects.json.Json

/** A TYPE AS JSON (specs/loop.md §3.6): the one tree's types are data, so a type is sent where its grammar is wanted (a
 * gateway that decodes under it builds `G.of` there, `TyJson.grammar`). An atom is its name (`"Int"`); a composite
 * an object of one key naming its kind:
 *
 * {{{
 * {"qty":[1,0,-1,0,0,0,0]} {"qty":null} {"enum":["a","b"]} {"many":T} {"several":["a","b"]} {"optional":T} {"record":[["k",T],..]}
 * {"variant":"class","cases":[["name",{"record":..}],..]} {"tuple":[T,..]} {"dep":F}
 * }}}
 *
 * and a family: `{"fixed":T} {"named":"ty"} {"each":"columns","item":F} {"manyOf":F} {"optionalOf":F}` (paths in
 * their text). `read(write(t)) == t` (`TyJsonSuite`). */
object TyJson:
  import Json.*

  def write(t: Ty): Json = t match
    case Ty.Qty(d) => obj("qty" -> d.fold(Null: Json)(x => Arr(x.e.map(n => Num(BigDecimal(n))))))
    case Ty.Enum(os) => obj("enum" -> Arr(os.map(Str(_)).toVector))
    case Ty.Many(i) => obj("many" -> write(i))
    case Ty.Several(os) => obj("several" -> Arr(os.map(Str(_)).toVector))
    case Ty.Optional(i) => obj("optional" -> write(i))
    case Ty.Record(fs) => obj("record" -> fields(fs))
    case Ty.Variant(k, cs) => obj("variant" -> Str(k), "cases" -> fields(cs))
    case Ty.Tuple(ts) => obj("tuple" -> Arr(ts.map(write).toVector))
    case Ty.Dep(f) => obj("dep" -> family(f))
    case atom => Str(atom.name)

  private def obj(kv: (String, Json)*): Json = Obj(kv.toVector)
  private def fields(fs: List[(String, Ty)]): Json = Arr(fs.map((k, t) => Arr(Vector(Str(k), write(t)))).toVector)

  def family(f: Family): Json = f match
    case Family.Fixed(t) => obj("fixed" -> write(t))
    case Family.Named(at) => obj("named" -> Str(at.show))
    case Family.Each(over, i) => obj("each" -> Str(over.show), "item" -> family(i))
    case Family.ManyOf(i) => obj("manyOf" -> family(i))
    case Family.OptionalOf(i) => obj("optionalOf" -> family(i))

  def read(j: Json): Either[String, Ty] = j match
    case Str(n) => atoms.get(n).toRight(s"'$n' names no type")
    case Obj(Vector(("qty", Null))) => Right(Ty.Qty(None))
    case Obj(Vector(("qty", Arr(es)))) => ints(es).map(e => Ty.Qty(Some(Dim(e))))
    case Obj(Vector(("enum", Arr(os)))) => strs(os).map(Ty.Enum(_))
    case Obj(Vector(("several", Arr(os)))) => strs(os).map(Ty.Several(_))
    case Obj(Vector(("many", i))) => read(i).map(Ty.Many(_))
    case Obj(Vector(("optional", i))) => read(i).map(Ty.Optional(_))
    case Obj(Vector(("record", fs))) => fieldsOf(fs).map(Ty.Record(_))
    case Obj(Vector(("variant", Str(k)), ("cases", cs))) => fieldsOf(cs).flatMap(ps =>
      Family.all(ps.map {
        case (n, r: Ty.Record) => Right(n -> r)
        case (n, other) => Left(s"case '$n' is ${other.name}, not a record") }).map(Ty.Variant(k, _)))
    case Obj(Vector(("tuple", Arr(ts)))) => Family.all(ts.toList.map(read)).map(Ty.Tuple(_))
    case Obj(Vector(("dep", f))) => familyOf(f).map(Ty.Dep(_))
    case other => Left(s"not a type: ${other.render.take(80)}")

  def read(text: String): Either[String, Ty] =
    scala.util.Try(Json.fromText(text)).toEither.left.map(e => s"not JSON: ${e.getMessage}").flatMap(read)

  def familyOf(j: Json): Either[String, Family] = j match
    case Obj(Vector(("fixed", t))) => read(t).map(Family.Fixed(_))
    case Obj(Vector(("named", Str(p)))) => Path.parse(p).map(Family.Named(_))
    case Obj(Vector(("each", Str(p)), ("item", i))) =>
      for o <- Path.parse(p); f <- familyOf(i) yield Family.Each(o, f)
    case Obj(Vector(("manyOf", i))) => familyOf(i).map(Family.ManyOf(_))
    case Obj(Vector(("optionalOf", i))) => familyOf(i).map(Family.OptionalOf(_))
    case other => Left(s"not a family: ${other.render.take(80)}")

  private val atoms: Map[String, Ty] =
    List(Ty.Bool, Ty.Int, Ty.Frac, Ty.Pct, Ty.Dec, Ty.Text, Ty.Ip, Ty.Cidr, Ty.Date).map(t => t.name -> t).toMap

  private def ints(xs: Vector[Json]): Either[String, Vector[Int]] =
    Family.all(xs.toList.map {
      case Num(n) if n.isValidInt => Right(n.toInt)
      case o => Left(s"not an exponent: ${o.render}") }).map(_.toVector)
  private def strs(xs: Vector[Json]): Either[String, List[String]] =
    Family.all(xs.toList.map { case Str(s) => Right(s); case o => Left(s"not a name: ${o.render}") })
  private def fieldsOf(j: Json): Either[String, List[(String, Ty)]] = j match
    case Arr(fs) => Family.all(fs.toList.map {
      case Arr(Vector(Str(k), t)) => read(t).map(k -> _)
      case o => Left(s"not a field: ${o.render.take(80)}") })
    case o => Left(s"not a list of fields: ${o.render.take(80)}")

  /** THE GRAMMAR A REQUEST ASKS FOR (`response_format: {"type":"weft_grammar","name":"schema","kind":<text>}`): the
   * text is one type, or a list of types the answer may be any one of (an amendment: a patch, or `{"fault":false}`) */
  def grammar(text: String): Either[String, G] =
    scala.util.Try(Json.fromText(text)).toEither.left.map(e => s"not JSON: ${e.getMessage}").flatMap {
      case Arr(ts) if ts.nonEmpty => Family.all(ts.toList.map(read)).map(xs => G.alts(xs.map(G.of)))
      case Arr(_) => Left("no type")
      case one => read(one).map(G.of)
    }

  /** the `kind` text of a request for any of `tys` */
  def kind(tys: List[Ty]): String = (tys match
    case List(one) => write(one)
    case many => Arr(many.map(write).toVector)).render

  /** the mode a decoder starts at for the `kind` of a `schema` request (`grammar`), or why there is none */
  def mode(kind: String): Either[String, SchemaMode] = grammar(kind).map(SchemaMode(_))
