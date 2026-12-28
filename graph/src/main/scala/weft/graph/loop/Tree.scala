package weft.graph.loop

/** WORKING WITH THE ONE TREE (specs/loop.md §3.3): a value (`Val`) is a tree, its type (`Ty`) the tree of what it
 * may be. This file edits and transforms it, for every class at once:
 *  - a PATH names a PLACE, in the text the validator already writes for mentions (`parts[2].value`); an optional
 *    and what it holds are one place: a path goes through it, and putting a plain value there puts it inside;
 *  - `Tree` reads and edits by path (get, put, insert, delete) and walks the tree (nodes, fold, bottom-up and top-down
 *    rewriting, rewriting to a fixed point);
 *  - an EDIT is data (`Edit`), a PATCH a list of edits; `Patch.diff` gives the patch from one value to another;
 *  - `Typing` checks a value against its type (with the path of every place that is wrong) and makes the typed
 *    edits: an edit whose result is not a value of the type is refused, and an atomic value can be put in its
 *    physical form; `Typing.patchOf` and the like edit a Scala value (a model) through its tree (`Typed`).
 * `Tree.parts` is the one place that knows the shapes of `Val`; everything else is written once over it. */
enum Step:
  /** a field of a record or of a case */
  case Field(name: String)
  /** an item of a list */
  case Index(i: Int)

  def show: String = this match
    case Field(n) => n
    case Index(i) => s"[$i]"

final case class Path(steps: List[Step]):
  def /(name: String): Path = Path(steps :+ Step.Field(name))
  def apply(i: Int): Path = Path(steps :+ Step.Index(i))
  def ++(that: Path): Path = Path(steps ++ that.steps)
  def isRoot: Boolean = steps.isEmpty
  def parent: Option[Path] = if isRoot then None else Some(Path(steps.init))
  def last: Option[Step] = steps.lastOption
  def startsWith(p: Path): Boolean = steps.startsWith(p.steps)
  def show: String = steps.zipWithIndex.map {
    case (Step.Field(n), 0) => n
    case (Step.Field(n), _) => "." + n
    case (s, _) => s.show }.mkString
  override def toString: String = if isRoot then "<root>" else show

object Path:
  val root: Path = Path(Nil)

  /** the text of a path back to the path: `a.b[2].c`; the empty text is the root */
  def parse(text: String): Either[String, Path] =
    val name = raw"[A-Za-z_][A-Za-z0-9_]*"
    val token = (raw"(?:^|\.)($name)|\[(\d+)\]").r
    val t = text.trim
    val ms = token.findAllMatchIn(t).toList
    val covered = ms.map(_.matched.length).sum == t.length && ms.zip(ms.drop(1)).forall((a, b) => a.end == b.start) &&
      ms.headOption.forall(_.start == 0)
    if t.isEmpty then Right(root)
    else if !covered || t.startsWith(".") then Left(s"'$t' is not a path (names with dots, [n] for an item)")
    else Right(Path(ms.map(m => if m.group(1) != null then Step.Field(m.group(1)) else Step.Index(m.group(2).toInt))))

/** an edit as data: what the loop's amender, a solver's normalisation or a person can ask of a value */
enum Edit:
  /** the node at the path becomes the value (an optional's place: the value goes inside it) */
  case Put(path: Path, value: Val)
  /** a new item of a list at the index (the index may be the size: at the end), or a new field of a record */
  case Insert(path: Path, value: Val)
  /** the item or the field goes; a place that is optional by type is emptied instead (`Typing`) */
  case Delete(path: Path)

  def show: String = this match
    case Put(p, v) => s"put $p = $v"
    case Insert(p, v) => s"insert $p = $v"
    case Delete(p) => s"delete $p"
  override def toString: String = show

object Tree:
  import Val.*

  /** THE ONE PLACE THAT KNOWS THE SHAPES: the children of a node (with the step to each; none for what an
   * optional holds) and how to build the node again from new children */
  def parts(v: Val): (List[(Option[Step], Val)], List[Val] => Val) = v match
    case VList(xs) => (xs.zipWithIndex.map((x, i) => Some(Step.Index(i)) -> x), ys => VList(ys))
    case VOpt(Some(x)) => (List(None -> x), ys => VOpt(Some(ys.head)))
    case VRec(fs) => (fs.map((k, x) => Some(Step.Field(k)) -> x), ys => VRec(fs.map(_._1).zip(ys)))
    case VCase(t, fs) => (fs.map((k, x) => Some(Step.Field(k)) -> x), ys => VCase(t, fs.map(_._1).zip(ys)))
    case leaf => (Nil, _ => leaf)

  def children(v: Val): List[Val] = parts(v)._1.map(_._2)

  /** THE NORMAL FORM OF A VALUE: an optional that holds an optional is that optional (the join; `Typing.normal`) */
  def normal(v: Val): Val = bottomUp(v) { case VOpt(Some(o: VOpt)) => o }

  /** an optional that holds a value is passed through on the way down */
  private def through(v: Val): Val = v match
    case VOpt(Some(x)) => through(x)
    case other => other

  // ---------- reading and editing by path ----------

  def get(v: Val, p: Path): Either[String, Val] =
    p.steps.foldLeft[Either[String, (Val, Path)]](Right(v -> Path.root)) {
      case (Right((at, here)), s) =>
        val there = Path(here.steps :+ s)
        step(through(at), s).map(_ -> there).left.map(e => s"$there: $e")
      case (bad, _) => bad }.map(_._1)

  private def step(v: Val, s: Step): Either[String, Val] = (v, s) match
    case (VList(xs), Step.Index(i)) => xs.lift(i).toRight(s"no item $i (the list has ${xs.size})")
    case (VRec(fs), Step.Field(k)) =>
      fs.find(_._1 == k).map(_._2).toRight(s"no field '$k' (fields: ${fs.map(_._1).mkString(", ")})")
    case (VCase(t, fs), Step.Field(k)) => fs.find(_._1 == k).map(_._2).toRight(s"case $t has no field '$k'")
    case (VOpt(None), _) => Left("the optional is empty")
    case (other, Step.Field(k)) => Left(s"'$k' asked of ${kind(other)}, which has no fields")
    case (other, Step.Index(i)) => Left(s"item $i asked of ${kind(other)}, which is not a list")

  /** the node at the path made new by `f`, every other node as it was */
  def modify(v: Val, p: Path)(f: Val => Either[String, Val]): Either[String, Val] =
    def go(at: Val, rest: List[Step], here: List[Step]): Either[String, Val] = (at, rest) match
      case (_, Nil) => f(at).left.map(e => if here.isEmpty then e else s"${Path(here)}: $e")
      case (VOpt(Some(x)), _) => go(x, rest, here).map(y => VOpt(Some(y)))
      case (_, s :: more) =>
        step(at, s).left.map(e => s"${Path(here :+ s)}: $e")
          .flatMap(child => go(child, more, here :+ s)).map(y => replace(at, s, y))
    go(v, p.steps, Nil)

  private def replace(v: Val, s: Step, y: Val): Val = (v, s) match
    case (VList(xs), Step.Index(i)) => VList(xs.updated(i, y))
    case (VRec(fs), Step.Field(k)) => VRec(fs.map((n, x) => if n == k then n -> y else n -> x))
    case (VCase(t, fs), Step.Field(k)) => VCase(t, fs.map((n, x) => if n == k then n -> y else n -> x))
    case _ => v

  /** the node at the path becomes `x`; at an optional's place a value that is not an optional goes inside it */
  def put(v: Val, p: Path, x: Val): Either[String, Val] = modify(v, p) {
    case VOpt(_) if !x.isInstanceOf[VOpt] => Right(VOpt(Some(x)))
    case _ => Right(x) }

  /** what is at the path, through an optional that holds a value */
  def content(v: Val, p: Path): Either[String, Val] = get(v, p).map(through)

  def insert(v: Val, p: Path, x: Val): Either[String, Val] = p.last match
    case None => Left("nothing can be inserted at the root")
    case Some(s) => modify(v, p.parent.get)(inside(_) { at =>
      (at, s) match
        case (VList(xs), Step.Index(i)) if i >= 0 && i <= xs.size => Right(VList(xs.patch(i, List(x), 0)))
        case (VList(xs), Step.Index(i)) => Left(s"no place $i in a list of ${xs.size}")
        case (VRec(fs), Step.Field(k)) if !fs.exists(_._1 == k) => Right(VRec(fs :+ (k -> x)))
        case (VCase(t, fs), Step.Field(k)) if !fs.exists(_._1 == k) => Right(VCase(t, fs :+ (k -> x)))
        case (_, Step.Field(k)) => Left(s"the field '$k' is there already (put changes it)")
        case (other, _) => Left(s"${kind(other)} takes no insertion") })

  def delete(v: Val, p: Path): Either[String, Val] = p.last match
    case None => Left("the root cannot be deleted")
    case Some(s) => modify(v, p.parent.get)(inside(_) { at =>
      (at, s) match
        case (VList(xs), Step.Index(i)) if xs.isDefinedAt(i) => Right(VList(xs.patch(i, Nil, 1)))
        case (VRec(fs), Step.Field(k)) if fs.exists(_._1 == k) => Right(VRec(fs.filterNot(_._1 == k)))
        case (VCase(t, fs), Step.Field(k)) if fs.exists(_._1 == k) => Right(VCase(t, fs.filterNot(_._1 == k)))
        case (other, _) => Left(s"nothing there to delete in ${kind(other)}") })

  /** `g` applied to what an optional holds, the optional kept around the result */
  private def inside(at: Val)(g: Val => Either[String, Val]): Either[String, Val] = at match
    case VOpt(Some(x)) => inside(x)(g).map(y => VOpt(Some(y)))
    case other => g(other)

  def apply(v: Val, e: Edit): Either[String, Val] = e match
    case Edit.Put(p, x) => put(v, p, x)
    case Edit.Insert(p, x) => insert(v, p, x)
    case Edit.Delete(p) => delete(v, p)

  // ---------- walking ----------

  /** every PLACE with its path and what it holds as stored, the root first (pre-order); an optional and what it holds
   * are one place */
  def nodes(v: Val): List[(Path, Val)] =
    def below(at: Val, here: Path): List[(Path, Val)] = parts(at)._1.flatMap {
      case (Some(st), x) => go(x, Path(here.steps :+ st))
      case (None, x) => below(x, here) }
    def go(at: Val, here: Path): List[(Path, Val)] = (here -> at) :: below(at, here)
    go(v, Path.root)

  /** the leaves (atomic values) with their paths */
  def leaves(v: Val): List[(Path, Val)] =
    nodes(v).map((p, x) => p -> through(x)).filter((_, x) => parts(x)._1.isEmpty && !x.isInstanceOf[VOpt])

  def fold[A](v: Val, z: A)(f: (A, Path, Val) => A): A = nodes(v).foldLeft(z)((a, n) => f(a, n._1, n._2))

  /** the places whose value (or what their optional holds) satisfies `pred` */
  def find(v: Val)(pred: Val => Boolean): List[Path] =
    nodes(v).collect { case (p, x) if pred(x) || pred(through(x)) => p }

  /** each node rewritten after its children (post-order): `f` sees the children already rewritten */
  def bottomUp(v: Val)(f: PartialFunction[Val, Val]): Val =
    val (kids, build) = parts(v)
    val here = if kids.isEmpty then v else build(kids.map(k => bottomUp(k._2)(f)))
    f.applyOrElse(here, identity[Val])

  /** each node rewritten before its children (pre-order): the children of the rewritten node are walked */
  def topDown(v: Val)(f: PartialFunction[Val, Val]): Val =
    val here = f.applyOrElse(v, identity[Val])
    val (kids, build) = parts(here)
    if kids.isEmpty then here else build(kids.map(k => topDown(k._2)(f)))

  /** bottom-up with the path of each node, for rewriting that depends on the place */
  def bottomUpAt(v: Val)(f: (Path, Val) => Val): Val =
    def go(at: Val, here: Path): Val =
      val (kids, build) = parts(at)
      val node = if kids.isEmpty then at
        else build(kids.map((s, x) => go(x, s.fold(here)(st => Path(here.steps :+ st)))))
      f(here, node)
    go(v, Path.root)

  /** rules applied bottom-up until none applies anywhere; `limit` rounds bound a rule set that does not terminate */
  def rewrite(v: Val, limit: Int = 100)(rule: Val => Option[Val]): Either[String, Val] =
    @annotation.tailrec
    def loop(at: Val, n: Int): Either[String, Val] =
      val next = bottomUp(at)(Function.unlift(rule))
      if next == at then Right(next)
      else if n >= limit then Left(s"the rules still change the value after $limit rounds")
      else loop(next, n + 1)
    loop(v, 1)

  def kind(v: Val): String = v match
    case VList(_) => "a list"
    case VOpt(_) => "an optional"
    case VRec(_) => "a record"
    case VCase(t, _) => s"the case $t"
    case leaf => s"${Val.tyOf(leaf).name} ${leaf.show}"

/** a patch: edits applied in order */
object Patch:
  def apply(v: Val, es: List[Edit]): Either[String, Val] =
    es.foldLeft[Either[String, Val]](Right(v))((acc, e) => acc.flatMap(Tree.apply(_, e)).left.map(m => s"$e: $m"))

  /** THE EDITS FROM `a` TO `b`: `Patch(a, diff(a, b)) == Right(b)`; nodes of one shape are compared inside, so a
   * changed value deep in a model is one `Put` of that value, not of the model; a list's common items are compared one
   * by one, the rest removed from its end or appended, which is what the language a model writes can say
   * (`PatchLang.write` is this diff, rendered) */
  def diff(a: Val, b: Val): List[Edit] = go(a, b, Path.root)

  private def go(a: Val, b: Val, here: Path): List[Edit] =
    import Val.*
    if a == b then Nil
    else (a, b) match
      case (VOpt(Some(x)), VOpt(Some(y))) => go(x, y, here)
      case (VRec(fa), VRec(fb)) if fa.map(_._1) == fb.map(_._1) =>
        fa.zip(fb).flatMap { case ((k, x), (_, y)) => go(x, y, here / k) }
      case (VCase(ta, fa), VCase(tb, fb)) if ta == tb && fa.map(_._1) == fb.map(_._1) =>
        fa.zip(fb).flatMap { case ((k, x), (_, y)) => go(x, y, here / k) }
      case (VList(xs), VList(ys)) => list(xs, ys, here)
      case _ => List(Edit.Put(here, b))

  /** a list: the items both have compared one by one, the rest deleted from the end (so the indices hold) or
   * appended */
  private def list(xs: List[Val], ys: List[Val], here: Path): List[Edit] =
    val common = math.min(xs.size, ys.size)
    val changed = xs.zip(ys).zipWithIndex.flatMap { case ((x, y), i) => go(x, y, here(i)) }
    val dels = (xs.size - 1 to common by -1).toList.map(i => Edit.Delete(here(i)))
    val ins = ys.drop(common).zipWithIndex.map((y, i) => Edit.Insert(here(common + i), y))
    changed ++ dels ++ ins

/** THE TYPE OF THE TREE AND THE TYPED EDITS */
object Typing:
  import Val.*

  /** THE NORMAL FORM OF A TYPE: an optional of an optional is joined into one (the monad's join, `Option.flatten`).
   * The nesting carries nothing a model can say: an optional and what it holds are one place, and both empties are one
   * JSON `null`. A list of lists is NOT joined: `[[1,2],[3]]` is not `[1,2,3]` (rows of a grid), and a path tells the
   * two apart. */
  def normal(ty: Ty): Ty = ty match
    case Ty.Optional(i) => normal(i) match
      case o: Ty.Optional => o
      case n => Ty.Optional(n)
    case Ty.Many(i) => Ty.Many(normal(i))
    case Ty.Record(fs) => Ty.Record(fs.map((k, t) => k -> normal(t)))
    case Ty.Variant(key, cs) =>
      Ty.Variant(key, cs.map((n, r) => n -> Ty.Record(r.fields.map((k, t) => k -> normal(t)))))
    case Ty.Tuple(ts) => Ty.Tuple(ts.map(normal))
    case atom => atom

  /** what makes a type no type: a field or a case named twice; a dependent field that reads a field after it */
  def wellFormed(ty: Ty): List[String] = ty match
    case Ty.Optional(i) => wellFormed(i)
    case Ty.Many(i) => wellFormed(i)
    case Ty.Tuple(ts) => ts.flatMap(wellFormed)
    case Ty.Record(fs) => twice(fs.map(_._1), "field") ++ Dep.wellFormed(fs) ++
        fs.flatMap(f => wellFormed(f._2).map(e => s"${f._1}: $e"))
    case Ty.Variant(_, cs) => twice(cs.map(_._1), "case") ++ cs.flatMap(c => wellFormed(c._2).map(e => s"${c._1}: $e"))
    case _ => Nil

  private def twice(names: List[String], what: String): List[String] =
    names.groupBy(identity).collect { case (n, ns) if ns.size > 1 => s"the $what '$n' twice" }.toList.sorted

  /** the places where `v` is not a value of `ty`, each with its path; empty: it is one */
  def check(ty: Ty, v: Val): List[String] = go(normal(ty), Tree.normal(v), Path.root)

  private def go(ty: Ty, v: Val, here: Path): List[String] =
    def no(what: String) = List(s"${if here.isRoot then "the value" else here.show}: $what")
    (ty, v) match
      case (s: Ty.Several, _) => go(Ty.listed(s), v, here)
      case (Ty.Many(i), VList(xs)) => xs.zipWithIndex.flatMap((x, n) => go(i, x, here(n)))
      case (Ty.Tuple(ts), VList(xs)) =>
        if ts.size != xs.size then no(s"${xs.size} items, the tuple has ${ts.size}")
        else ts.zip(xs).zipWithIndex.flatMap { case ((t, x), n) => go(t, x, here(n)) }
      case (Ty.Optional(_), VOpt(None)) => Nil
      case (Ty.Optional(i), VOpt(Some(x))) => go(i, x, here)
      case (Ty.Record(fs), VRec(vs)) => fields(fs, vs, here)
      case (Ty.Variant(_, cs), VCase(t, vs)) => cs.find(_._1 == t) match
        case Some((_, r)) => fields(r.fields, vs, here)
        case None => no(s"'$t' is none of the cases ${cs.map(_._1).mkString(", ")}")
      case (Ty.Enum(os), VEnum(t)) => if os.contains(t) then Nil else no(s"'$t' is none of ${os.mkString(", ")}")
      case (Ty.Qty(dim), VQty(q)) =>
        if dim.forall(_ == q.quantity.dim) then Nil else no(s"${q.text} has the wrong dimension")
      case (a, x) if a.atomic && Val.tyOf(x) == a => Nil
      case (a, x) => no(s"expected ${a.name}, found ${Tree.kind(x)}")

  private def fields(fs0: List[(String, Ty)], vs: List[(String, Val)], here: Path): List[String] =
    Dep.resolve(fs0, VRec(vs)).fold(e => List(s"${if here.isRoot then "the value" else here.show}: $e"), fs =>
      resolved(fs, vs, here))

  private def resolved(fs: List[(String, Ty)], vs: List[(String, Val)], here: Path): List[String] =
    val missing = fs.collect {
      case (k, t) if !vs.exists(_._1 == k) && !t.isInstanceOf[Ty.Optional] => s"${(here / k).show}: missing" }
    val extra = vs.collect { case (k, _) if !fs.exists(_._1 == k) => s"${(here / k).show}: no such field" }
    missing ++ extra ++ fs.flatMap((k, t) => vs.find(_._1 == k).toList.flatMap(kv => go(t, kv._2, here / k)))

  /** the type of the node at the path; the value picks the case of a variant */
  def at(ty: Ty, v: Val, p: Path): Either[String, Ty] =
    def go(t: Ty, x: Val, rest: List[Step], here: Path): Either[String, Ty] = (t, rest) match
      case (_, Nil) => Right(t)
      case (Ty.Optional(i), _) => x match
        case VOpt(Some(y)) => go(i, y, rest, here)
        case _ => go(i, x, rest, here)
      case (Ty.Many(i), (s @ Step.Index(n)) :: more) => x match
        case VList(xs) => go(i, xs.lift(n).getOrElse(VOpt(None)), more, Path(here.steps :+ s))
        case _ => go(i, VOpt(None), more, Path(here.steps :+ s))
      case (Ty.Tuple(ts), (s @ Step.Index(n)) :: more) => ts.lift(n) match
        case Some(it) => go(it, x match { case VList(xs) => xs.lift(n).getOrElse(VOpt(None)); case _ => VOpt(None) },
          more, Path(here.steps :+ s))
        case None => Left(s"${Path(here.steps :+ s).show}: the tuple has ${ts.size} items")
      case (Ty.Record(fs0), (s @ Step.Field(k)) :: more) =>
        Dep.resolve(fs0, x).toOption.getOrElse(fs0).find(_._1 == k) match
          case Some((_, ft)) => go(ft, Tree.get(x, Path(List(s))).getOrElse(VOpt(None)), more, here / k)
          case None => Left(s"${(here / k).show}: no such field")
      case (Ty.Variant(_, cs), (s @ Step.Field(k)) :: more) => x match
        case VCase(tag, _) => cs.find(_._1 == tag).toRight(s"$here: no case '$tag'").flatMap(c => go(c._2, x match
            case VCase(_, vs) => VRec(vs)
            case o => o, rest, here))
        case _ => Left(s"${(here / k).show}: the case is not known, so neither is its field")
      case (_, s :: _) => Left(s"${Path(here.steps :+ s).show}: ${t.name} has no ${s.show}")
    go(normal(ty), Tree.normal(v), p.steps, Path.root)

  /** an edit, refused when its result is not a value of the type; deleting an optional field empties it instead */
  def edit(ty: Ty, v: Val, e: Edit): Either[String, Val] = patch(ty, v, List(e))

  /** THE EDITS MADE IN ORDER, THEN THE RESULT CHECKED WHOLE against the type: a patch is one change (a column's type
   * and its cells changed together is a good patch, though neither alone is), and the places of its edits may move
   * as it is made (a remove before them). An edit at an optional's place puts the value inside it; a delete of an
   * optional field empties it, of a required one is refused. */
  def patch(ty0: Ty, v0: Val, es: List[Edit]): Either[String, Val] =
    val (ty, v) = (normal(ty0), Tree.normal(v0))
    es.foldLeft[Either[String, Val]](Right(v)) { (acc, e) => acc.flatMap { cur =>
      def optionalAt(p: Path) = at(ty, cur, p).exists(_.isInstanceOf[Ty.Optional])
      val made = e match
        case Edit.Delete(p) if p.last.exists(_.isInstanceOf[Step.Field]) =>
          if optionalAt(p) then Right(Edit.Put(p, VOpt(None))) else Left(s"${p.show}: missing")
        case Edit.Put(p, x) if !x.isInstanceOf[VOpt] && optionalAt(p) => Right(Edit.Put(p, VOpt(Some(x))))
        case Edit.Insert(p, x) if !x.isInstanceOf[VOpt] && optionalAt(p) => Right(Edit.Insert(p, VOpt(Some(x))))
        case other => Right(other)
      made.flatMap(Tree.apply(cur, _)).left.map(m => s"$e: $m") } }
      .flatMap { r =>
        val bad = check(ty, r)
        if bad.isEmpty then Right(r) else Left(s"${es.mkString(", ")}: ${bad.mkString("; ")}") }

  /** put an atomic value given in its PHYSICAL form, read by the type of its place: `parts[1].value` = "2.2 kohm" */
  def putText(ty: Ty, v: Val, p: Path, text: String): Either[String, Val] =
    at(ty, v, p).flatMap {
      case Ty.Optional(i) if i.atomic => Ty.read(i, text)
      case t => Ty.read(t, text) }.left.map(e => s"$p: $e").flatMap(x => edit(ty, v, Edit.Put(p, x)))

  /** a rewrite whose result must still be a value of the type */
  def bottomUp(ty: Ty, v: Val)(f: PartialFunction[Val, Val]): Either[String, Val] =
    val r = Tree.bottomUp(v)(f)
    val bad = check(ty, r)
    if bad.isEmpty then Right(r) else Left(bad.mkString("; "))

  // ---------- a Scala value (a model) edited through its tree ----------

  /** the tree of a Scala value back to the value, or why it is not one */
  def back[A](v: Val)(using t: Typed[A]): Either[String, A] =
    scala.util.Try(t.fromVal(v, "")).toEither.left.map(_.getMessage)

  /** a Scala value edited through its tree: the edits typed, the result read back as the Scala type */
  def patchOf[A](a: A, es: List[Edit])(using t: Typed[A]): Either[String, A] =
    patch(t.ty, t.toVal(a), es).flatMap(back[A])

  /** an atomic place of a Scala value put in its physical form: a model's `parts[1].value` = "250 ohm" */
  def putTextOf[A](a: A, p: Path, text: String)(using t: Typed[A]): Either[String, A] =
    putText(t.ty, t.toVal(a), p, text).flatMap(back[A])

  /** a rewrite of a Scala value's tree, the result still of the type */
  def rewriteOf[A](a: A)(f: PartialFunction[Val, Val])(using t: Typed[A]): Either[String, A] =
    bottomUp(t.ty, t.toVal(a))(f).flatMap(back[A])

  def diffOf[A](a: A, b: A)(using t: Typed[A]): List[Edit] = Patch.diff(t.toVal(a), t.toVal(b))
