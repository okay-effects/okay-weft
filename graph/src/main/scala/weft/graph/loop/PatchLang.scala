package weft.graph.loop

import okay.effects.json.Json

/** THE EDITS A MODEL WRITES (specs/loop.md §3.4): a patch to a value is itself a value of a TYPE made from the
 * value's type and the value as it is, so the tools of the one tree serve it unchanged: its grammar is
 * `G.of(PatchLang.ty(..))` (a path that is not a place of the value, or a value not of its place's type, cannot be
 * written), its template is `Doc.describe`, its wire is `Wire`. The model writes
 *
 * {{{
 * {"put":[{"at":"parts[1].value","value":"250 ohm"}],"append":[{"to":"parts","value":{...}}],"remove":["parts[3]"]}
 * }}}
 *
 *  - `put`: a place takes a new value (the place's own type; `null` empties an optional);
 *  - `append`: a list takes a new item at its end;
 *  - `remove`: list items go.
 * The edits are made in that order, puts and removes by the paths of the value as it was (removes from the last item,
 * so the paths hold), appends after; each edit is checked where it touched (`Typing.edit`), the whole read back by the
 * Scala type (`applyTo`). */
object PatchLang:
  import Val.*

  /** the places a put may name: every place but the root, each with its type */
  def puts(ty: Ty, v: Val): List[(String, Ty)] = places(ty, v).filterNot(_._1.isRoot).map((p, t) => p.show -> t)

  /** the lists an item may be appended to, each with its item type */
  def appends(ty: Ty, v: Val): List[(String, Ty)] =
    places(ty, v).flatMap((p, t) => unopt(t) match { case Ty.Many(i) => List(p.show -> i); case _ => Nil })

  private def unopt(t: Ty): Ty = t match { case Ty.Optional(i) => i; case o => o }

  /** the items that may be removed */
  def removes(ty: Ty, v: Val): List[String] =
    places(ty, v).collect { case (p, _) if p.last.exists(_.isInstanceOf[Step.Index]) => p.show }

  private def places(ty0: Ty, v0: Val): List[(Path, Ty)] =
    val (ty, v) = (Typing.normal(ty0), Tree.normal(v0))
    Tree.nodes(v).flatMap((p, _) => Typing.at(ty, v, p).toOption.map(p -> _))

  /** THE TYPE OF A PATCH to `v` of type `ty`: a record of three lists; a put's and an append's case is named by its
   * path (`at`, `to`), so the value that follows is of that place's type */
  def ty(ty: Ty, v: Val): Ty =
    def cases(ps: List[(String, Ty)]): List[(String, Ty.Record)] = ps.map((p, t) => p -> Ty.Record(List("value" -> t)))
    def many(key: String, ps: List[(String, Ty)]): Ty =
      if ps.isEmpty then Ty.Many(Ty.Enum(Nil)) else Ty.Many(Ty.Variant(key, cases(ps)))
    val rs = removes(ty, v)
    Ty.Record(List("put" -> many("at", puts(ty, v)), "append" -> many("to", appends(ty, v)),
      "remove" -> Ty.Many(Ty.Enum(rs))))

  /** the grammar of a patch: what a writer decoding under it can produce is a patch of this value */
  def grammar(ty0: Ty, v: Val): G = G.of(ty(ty0, v))

  /** a patch's JSON to the edits, in the order they are made: the puts and the removes name places of the value as it
   * is (the removes from the last, so the paths of the others hold), the appends the lists after the removes */
  def edits(ty0: Ty, v: Val, j: Json): Either[String, List[Edit]] =
    scala.util.Try(Wire.fromJson(ty(ty0, v), j, "")).toEither.left.map(e => placed(j, e.getMessage)).flatMap {
      case VRec(fs) =>
        def list(k: String) = fs.collectFirst { case (`k`, VList(xs)) => xs }.getOrElse(Nil)
        for
          puts <- seq(list("put").collect { case VCase(at, List(("value", x))) => Path.parse(at).map(Edit.Put(_, x)) })
          removes <- seq(list("remove").collect { case VEnum(at) => Path.parse(at) })
          gone = removes.distinct.sortWith((a, b) => later(a.steps, b.steps)).map(Edit.Delete(_))
          before <- Patch(v, puts ++ gone)
          appends <- list("append").collect { case VCase(to, List(("value", x))) => to -> x }
            .foldLeft[Either[String, (Val, List[Edit])]](Right(before -> Nil)) {
              case (Right((cur, acc)), (to, x)) =>
                for
                  p <- Path.parse(to)
                  n <- Tree.content(cur, p).map(Tree.children(_).size)
                  e = Edit.Insert(p(n), x)
                  next <- Tree.apply(cur, e)
                yield next -> (acc :+ e)
              case (bad, _) => bad }.map(_._2)
        yield puts ++ gone ++ appends
      case other => Left(s"a patch is a record, found ${Tree.kind(other)}") }

  /** `a` after `b` in a walk of the tree: an item with a greater index, or a place inside `b` */
  private def later(a: List[Step], b: List[Step]): Boolean = (a, b) match
    case (Nil, _) => false
    case (_, Nil) => true
    case (Step.Index(x) :: as, Step.Index(y) :: bs) => if x != y then x > y else later(as, bs)
    case (Step.Field(x) :: as, Step.Field(y) :: bs) => if x != y then x > y else later(as, bs)
    case (_ :: as, _ :: bs) => later(as, bs)

  private def seq[A](xs: List[Either[String, A]]): Either[String, List[A]] =
    xs.foldRight[Either[String, List[A]]](Right(Nil))((x, acc) => x.flatMap(a => acc.map(a :: _)))

  /** the patch read and made, the result checked against the type */
  def apply(ty: Ty, v: Val, j: Json): Either[String, Val] = edits(ty, v, j).flatMap(Typing.patch(ty, v, _))

  /** the same to a Scala value (a model) through its `Typed` */
  def applyTo[A](a: A, j: Json)(using t: Typed[A]): Either[String, A] =
    apply(t.ty, t.toVal(a), j).flatMap(Typing.back[A])

  /** THE PATCH FROM `a` TO `b`, in the language a writer writes: records and cases of one shape compared inside, a
   * list's common items compared one by one, the rest removed from its end or appended; anything else is put whole */
  def write(ty0: Ty, a0: Val, b0: Val): Json =
    val (ty, a, b) = (Typing.normal(ty0), Tree.normal(a0), Tree.normal(b0))
    val puts = List.newBuilder[Json]; val appends = List.newBuilder[Json]; val removes = List.newBuilder[Json]
    def tyAt(p: Path) = Typing.at(ty, a, p).getOrElse(Ty.Text)
    // a plain value at an optional's place is what the optional holds
    def wire(t: Ty, y: Val) = (t, y) match
      case (Ty.Optional(i), x) if !x.isInstanceOf[VOpt] => Wire.toJson(i, x)
      case _ => Wire.toJson(t, y)
    def go(x: Val, y: Val, here: Path): Unit =
      if x != y then (x, y) match
        case (VOpt(Some(u)), VOpt(Some(w))) => go(u, w, here)
        case (VRec(fx), VRec(fy)) if fx.map(_._1) == fy.map(_._1) =>
          fx.zip(fy).foreach { case ((k, u), (_, w)) => go(u, w, here / k) }
        case (VCase(tx, fx), VCase(ty2, fy)) if tx == ty2 && fx.map(_._1) == fy.map(_._1) =>
          fx.zip(fy).foreach { case ((k, u), (_, w)) => go(u, w, here / k) }
        case (VList(xs), VList(ys)) =>
          xs.zip(ys).zipWithIndex.foreach { case ((u, w), i) => go(u, w, here(i)) }
          (xs.size - 1 to ys.size by -1).foreach(i => removes += Json.str(here(i).show))
          val item = unopt(tyAt(here)) match { case Ty.Many(i) => i; case o => o }
          ys.drop(xs.size).foreach(w => appends += Json.obj("to" -> Json.str(here.show), "value" -> wire(item, w)))
        case _ if here.isRoot => puts ++= Nil                       // a patch does not replace the whole value
        case _ => puts += Json.obj("at" -> Json.str(here.show), "value" -> wire(tyAt(here), y))
    go(a, b, Path.root)
    Json.obj("put" -> Json.Arr(puts.result().toVector), "append" -> Json.Arr(appends.result().toVector),
      "remove" -> Json.Arr(removes.result().toVector))

  /** a refusal of the patch's wire names the model's place, not the place in the patch: `put[0].value` is the value
   * put at `parts[1].value` */
  private def placed(j: Json, msg: String): String =
    raw"(put|append)\[(\d+)\]\.value".r.replaceAllIn(msg, m =>
      val at = j.field(m.group(1)).flatMap(_.list.lift(m.group(2).toInt))
        .flatMap(_.field(if m.group(1) == "put" then "at" else "to")).collect { case Json.Str(s) => s }
      val shown = at.fold(m.matched)(p => if m.group(1) == "put" then p else s"$p[new]")
      scala.util.matching.Regex.quoteReplacement(shown))

  // ---------- what a writer is shown, when no grammar holds it (a remote model) ----------

  /** the form of a patch, in words */
  val form: String =
    """{"put":[{"at":"<place>","value":<its new value>}],"append":[{"to":"<list>","value":<a new item>}],""" +
    """"remove":["<item>"]} (each list may be empty; values in the form the model's JSON has them)"""

  /** the places of a value a patch may name: each leaf with its value and type, each list with the form of an item */
  def shown(ty0: Ty, v0: Val): String =
    val (ty, v) = (Typing.normal(ty0), Tree.normal(v0))
    val leaves = Tree.leaves(v).filterNot(_._1.isRoot).map((p, x) =>
      s"${p.show} = ${x.show} (${Typing.at(ty, v, p).toOption.filter(Typing.check(_, x).isEmpty)
        .fold(Val.tyOf(x).name)(t => unopt(t).name)})")
    val empty = Tree.nodes(v).collect { case (p, VOpt(None)) => s"${p.show} = null (optional)" }
    val lists = appends(ty, v).map((p, i) => s"$p: a list of ${Doc.describe(i)}")
    ("Places:" :: leaves ++ empty ++ ("Lists:" :: lists)).mkString("\n")

  /** is this JSON a patch (it names at least one of the three lists) */
  def isPatch(j: Json): Boolean = List("put", "append", "remove").exists(j.field(_).nonEmpty)

  /** a patch with its missing lists given as empty */
  def complete(j: Json): Json =
    Json.Obj(List("put", "append", "remove").map(k => k -> j.field(k).getOrElse(Json.Arr(Vector.empty))).toVector)
