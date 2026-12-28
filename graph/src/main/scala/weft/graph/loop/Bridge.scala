package weft.graph.loop

import okay.effects.shape.{Family as SFamily, Path as SPath, Schema}

/** THE BRIDGE TO OKAY-SIMPLE'S SHAPES (specs/loop.md §3.7): a loop type (`Ty`) as a `Schema`, the erased shape every
 * interpretation of okay-simple's `shape` module reads — the decoder (`Schema.structural`), JSON Schema, a face. Same
 * tree, other vocabulary; what the loop alone adds (the logical values `Val`, the solvers) stays here. */
object Bridge:
  def schema(ty: Ty): Schema = ty match
    case Ty.Bool => Schema.Bool
    case Ty.Int => Schema.Integer(Nil)
    case Ty.Dec => Schema.Number(Nil)
    case Ty.Text => Schema.Text(Nil)
    case Ty.Enum(os) => Schema.Choice(os)
    case s: Ty.Several => schema(Ty.listed(s))
    case Ty.Many(i) => Schema.Many(schema(i), 0, None)
    case Ty.Optional(i) => Schema.Optional(schema(i))
    case Ty.Record(fs) => record(fs)
    case Ty.Variant(key, cs) => Schema.OneOf(cs.map((n, r) => n -> record(r.fields)).toVector, key)
    case Ty.Tuple(is) => Schema.Tuple(is.map(schema).toVector)
    case Ty.Dep(f) => Schema.Dep(family(f))
    case a => Schema.Scalar(kind(a), Ty.form(a).getOrElse(okay.effects.shape.Form.lit("")))

  /** a scalar's kind: the type's name (a quantity of a dimension is still a `Qty`) */
  def kind(ty: Ty): String = ty.name

  private def record(fs: List[(String, Ty)]): Schema =
    Schema.Record(fs.map((k, t) => Schema.Field(k, schema(t), None, None, secret = false, default = None)).toVector)

  def family(f: Family): SFamily = f match
    case Family.Fixed(t) => SFamily.Fixed(schema(t))
    case Family.Named(at) => SFamily.Named(path(at), Ty.named.map((n, t) => n -> schema(t)))
    case Family.Each(over, item) => SFamily.Each(path(over), family(item))
    case Family.ManyOf(i) => SFamily.ManyOf(family(i))
    case Family.OptionalOf(i) => SFamily.OptionalOf(family(i))

  def path(p: Path): SPath = SPath.parse(p.show).getOrElse(SPath.root)
