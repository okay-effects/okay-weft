package weft.graph.loop

/** DEPENDENT TYPES, SELF-CONTAINED (specs/loop.md §3.5): one kind of type, `Ty.Dep(family)`, the type of a FIELD made
 * from the values of the fields before it in its record (that record is a dependent pair, Σ); every other type stays
 * what it was, and a record stays a `Ty.Record`. A record with such fields RESOLVES, against its value, to a plain
 * `Ty.Record`, so every interpretation of the one tree that has a value at hand
 * (the check, the type of a place, the edits, the patch language, the wire) works on the resolved record unchanged;
 * only the grammar, which runs before the value exists, reads the dependency itself (`G.Bind`).
 *
 * A field's type is a FAMILY, as DATA, not a function: so it can be shown to a writer, sent to a gateway and
 * compared, as every other type can. The families:
 *  - `Fixed(ty)`: no dependency;
 *  - `Named(at)`: the type named by the value at `at` (a column's `"ty":"Int"` names `Ty.Int`);
 *  - `Each(over, item)`: a TUPLE with one item per element of the list at `over`, the item's family read in that
 *    element (a table's row: one cell per column, each of its column's type);
 *  - `ManyOf(f)`, `OptionalOf(f)`: a list, an optional, of a family (a table's rows).
 * Paths are read from the record (and, inside `Each`, from the element). */
enum Family:
  case Fixed(ty: Ty)
  case Named(at: Path)
  case Each(over: Path, item: Family)
  case ManyOf(item: Family)
  case OptionalOf(item: Family)

  /** the type this family gives in `ctx` (the record as read so far, or an element of an `Each`) */
  def resolve(ctx: Val): Either[String, Ty] = this match
    case Fixed(t) => Right(t)
    case Named(at) => Tree.content(ctx, at).flatMap {
      case Val.VEnum(n) => Ty.named.get(n).toRight(s"'$n' names no type")
      case Val.VText(n) => Ty.named.get(n).toRight(s"'$n' names no type")
      case other => Left(s"$at: ${Tree.kind(other)} names no type") }
    case Each(over, item) => Tree.content(ctx, over).flatMap {
      case Val.VList(xs) => Family.all(xs.map(item.resolve)).map(Ty.Tuple(_))
      case other => Left(s"$over: ${Tree.kind(other)} is not a list") }
    case ManyOf(i) => i.resolve(ctx).map(Ty.Many(_))
    case OptionalOf(i) => i.resolve(ctx).map(Ty.Optional(_))

  /** the fields of the record this family reads (the first step of each of its paths at the record's level) */
  def reads: Set[String] = this match
    case Fixed(_) => Set.empty
    case Named(at) => at.steps.headOption.collect { case Step.Field(k) => k }.toSet
    case Each(over, _) => over.steps.headOption.collect { case Step.Field(k) => k }.toSet
    case ManyOf(i) => i.reads
    case OptionalOf(i) => i.reads

  /** the family in words, for a writer's template */
  def describe: String = this match
    case Fixed(t) => Doc.describe(t)
    case Named(at) => s"\"<a value of the type named at ${at.show}>\""
    case Each(over, item) => s"[<one per element of ${over.show}: ${item.describe}>]"
    case ManyOf(i) => s"[${i.describe}, ...]"
    case OptionalOf(i) => s"${i.describe}|null"

object Family:
  def all[A](xs: List[Either[String, A]]): Either[String, List[A]] =
    xs.foldRight[Either[String, List[A]]](Right(Nil))((x, acc) => x.flatMap(a => acc.map(a :: _)))

/** a record whose fields may have dependent types (`Ty.Dep`): the Σ record */
object Dep:
  /** the record's field types, each `Dep` resolved against the record's value `v` (a record, or a case's fields) */
  def resolve(fields: List[(String, Ty)], v: Val): Either[String, List[(String, Ty)]] =
    if !fields.exists(_._2.isInstanceOf[Ty.Dep]) then Right(fields)
    else
      val ctx = v match
        case r: Val.VRec => r
        case Val.VCase(_, fs) => Val.VRec(fs)
        case _ => Val.VRec(Nil)
      Family.all(fields.map {
        case (k, Ty.Dep(f)) => f.resolve(ctx).map(k -> _).left.map(e => s"$k: $e")
        case kt => Right(kt) })

  /** a field may depend only on fields before it (a writer writes them first, a grammar reads them first), and a
   * dependent type is a field's type only */
  def wellFormed(fields: List[(String, Ty)]): List[String] =
    fields.zipWithIndex.flatMap {
      case ((k, Ty.Dep(f)), i) =>
        val before = fields.take(i).map(_._1).toSet
        f.reads.filterNot(before).toList.sorted.map(r => s"$k: depends on '$r', which does not come before it")
      case _ => Nil }
