package weft.graph

import weft.Constraint

/** THE PLAN'S GRAMMAR (SPEC §17.6): the characters a plan may be made of, one at a time, so that every text it accepts is a
 * plan that passes `Plan.check` — not a form to be refused afterwards. Compact JSON (no whitespace), the keys in the
 * order id, kind, how, deps, schema, goal; and with it the rules of the plan: an id is new, a dependency is an earlier
 * node (so no cycle and none unknown), the answer is the last node and a calc/vote/pick one with a dependency (so two
 * levels), at most `Planning.maxNodes` nodes, the answer rests on a check or a vote (the plan as a proof; a vote answer
 * is its own), a model's goal says what it needs in words, a vote is two routes that do not rest on each other, and a
 * calc goal is an expression over exactly its dependencies' `$ids`.
 *
 * `want` is the kind of answer the task asks for (`num`, `ints`, `str`; empty: not said): the answer node cannot write
 * a schema that cannot give it - a fixed choice for a number, a number for a word.
 *
 * A `Mode` is a state; `next` moves it by one character or says the character is impossible; `done` says the text may end. */
object PlanGrammar:
  val maxNodes: Int = Planning.maxNodes
  private val maxGoal = 300
  private val maxExpr = 160
  private val maxDepth = 6

  sealed trait Mode extends GrammarMode:
    def next(c: Char): Option[Mode]
    override def done: Boolean = false

  def start(want: String = ""): Mode = Lit("""{"nodes":[""", () => Node(Vector.empty, want))

  /** the characters of `s`, then what follows */
  private final case class Lit(rest: String, k: () => Mode) extends Mode:
    def next(c: Char): Option[Mode] =
      if rest.head != c then None else if rest.length == 1 then Some(k()) else Some(Lit(rest.tail, k))

  /** one of several texts (none a prefix of another), then what that one leads to */
  private final case class Pick(typed: String, options: Vector[(String, () => Mode)]) extends Mode:
    def next(c: Char): Option[Mode] =
      // every option starts with what is typed: a character no option continues with is turned away without building anything
      val at = typed.length
      if !options.exists(o => o._1.length > at && o._1.charAt(at) == c) then None else step(c)
    private def step(c: Char): Option[Mode] =
      val t = typed + c
      options.filter(_._1.startsWith(t)) match
        case Vector() => None
        case Vector((s, k)) if s == t => Some(k())
        case some => some.find(_._1 == t).map(_._2()).orElse(Some(Pick(t, some)))

  /** a new name, closed by its quote */
  private final case class Ident(buf: String, taken: Vector[String], k: String => Mode) extends Mode:
    def next(c: Char): Option[Mode] =
      if c == '"' then (if buf.nonEmpty && !taken.contains(buf) then Some(k(buf)) else None)
      else if (c.isLower && c < 128) || (buf.nonEmpty && (c.isDigit || c == '_')) then
        val b = buf + c
        if b.length > 12 || (b.length == 12 && taken.contains(b)) then None else Some(Ident(b, taken, k))
      else None

  /** words, closed by a quote (no backslash, no control character); `needLetter` for a goal that must say what it means
    * in words (a model's, a prog's), not only point at a `$id`: a letter inside a `$id` is no word */
  private final case class Text(len: Int, minLen: Int, k: () => Mode, letters: Int = 0, inId: Boolean = false,
      needLetter: Boolean = false) extends Mode:
    def next(c: Char): Option[Mode] =
      if c == '"' then (if len >= minLen && (!needLetter || letters > 0) then Some(k()) else None)
      else if c == '\\' || c < ' ' || c == '�' || len >= maxGoal then None
      else
        val id = c == '$' || (inId && ((c.isLower && c < 128) || c.isDigit || c == '_'))
        Some(Text(len + 1, minLen, k, if c.isLetter && !id then letters + 1 else letters, id, needLetter))

  /** the symbols of a choice schema, closed by a quote: the text is kept, for the rules that later read them */
  private final case class Options(buf: String, k: String => Mode) extends Mode:
    def next(c: Char): Option[Mode] =
      if c == '"' then (if buf.nonEmpty then Some(k(buf)) else None)
      else if c == '\\' || c < ' ' || c == '�' || buf.length >= maxGoal then None
      else Some(Options(buf + c, k))

  /** an arithmetic expression over `vars` (the node's dependencies), closed by a quote; after `maxExpr` characters only
    * what leads to the end is allowed */
  private final case class Expr(len: Int, depth: Int, where: Expr.Where, vars: Vector[String], k: () => Mode) extends Mode:
    import Expr.*
    private def late = len >= maxExpr - 40
    private def ops = "+-*/^"
    def next(c: Char): Option[Mode] =
      def go(w: Where, d: Int = depth) = Some(Expr(len + 1, d, w, vars, k))
      where match
        case Operand(signed) =>
          if c.isDigit then go(InNum(false))
          else if c == '$' && vars.nonEmpty then go(InVar(""))
          else if c == '(' && !late && depth < maxDepth then go(Operand(true), depth + 1)
          else if c == '-' && !signed && !late then go(Operand(true))
          else None
        case InNum(dot) =>
          if c.isDigit then go(InNum(dot))
          else if c == '.' && !dot then go(InNum(true))
          else after(c)
        case InVar(buf) =>
          if (c.isLower && c < 128 || c.isDigit || c == '_') && vars.exists(_.startsWith(buf + c)) then go(InVar(buf + c))
          else if vars.contains(buf) then after(c)
          else None
        case After => after(c)
    private def after(c: Char): Option[Mode] =
      if ops.contains(c) && !late then Some(Expr(len + 1, depth, Operand(false), vars, k))
      else if c == ')' && depth > 0 then Some(Expr(len + 1, depth - 1, After, vars, k))
      else if c == '"' && depth == 0 then Some(k())
      else None
  private object Expr:
    sealed trait Where
    final case class Operand(signed: Boolean) extends Where
    final case class InNum(dot: Boolean) extends Where
    final case class InVar(buf: String) extends Where
    case object After extends Where
    def apply(vars: Vector[String], k: () => Mode): Mode = new Expr(0, 0, Operand(false), vars, k)

  /** the plan so far: the nodes written, each with the ids it rests on, whether it is a proof (a check or a vote,
    * itself or among what it rests on), and the symbols of a choice schema (none for another) */
  private final case class Written(id: String, deps: Vector[String], proof: Boolean, options: Vector[String] = Vector.empty)

  private def Node(written: Vector[Written], want: String): Mode =
    Lit("""{"id":"""" , () => Ident("", written.map(_.id), id => nodeBody(written, id, want)))

  private def nodeBody(written: Vector[Written], id: String, want: String): Mode =
    val last = written.length == maxNodes - 1
    val canAnswer = written.exists(_.proof) || votePossible(written)
    val base =
      if written.isEmpty then Vector("assume", "derive")
      else if last then Vector("answer")
      else Vector("assume", "derive", "check", "merge", "answer")
    // an answer must be able to rest on a proof (or a vote): before the last slot, a check is forced when none can
    val kinds =
      if last then base
      else if !canAnswer && written.length == maxNodes - 2 then Vector("check")
      else base.filter(k => k != "answer" || canAnswer)
    val kindOptions = kinds.map(k => (s"""$k"""" , () => afterKind(written, id, k, want)))
    Lit(""","kind":"""", () => Pick("", kindOptions))

  /** the tools of a plan: those that come with the graph, and what the planner says it has besides, after a `+` in what it
   * wants (`num+book`): the endpoint that decodes the plan need not have them itself */
  private def names(want: String): Vector[String] =
    (Exact.standard.names ++ want.split('+').drop(1).filter(_ == BookSystem.name)).distinct

  private def afterKind(written: Vector[Written], id: String, kind: String, want: String): Mode =
    val base =
      // an answer is a proof itself by voting; a calc or pick one needs a proof already in what it can rest on
      if kind == "answer" then (if written.exists(_.proof) then Vector("calc", "vote", "pick") else Vector("vote"))
      else if written.isEmpty then "model" +: names(want)
      else "model" +: (names(want) ++ Vector("vote", "pick"))
    // a vote needs two routes that do not rest on each other; a route needs a reader whose symbols are all written
    val hows0 = if votePossible(written) then base else base.filterNot(_ == "vote")
    val hows = if kind != "answer" && written.exists(routeable(written, _)) then hows0 :+ "route" else hows0
    Lit(""","how":"""", () => Pick("", hows.map(h => (s"""$h"""" , () => afterHow(written, id, kind, h, want)))))

  private def afterHow(written: Vector[Written], id: String, kind: String, how: String, want: String): Mode =
    if how == "route" then Lit(""","deps":[""", () => routeDeps(written, id, kind, want))
    else
      val needs = if how == "vote" then 2 else if kind == "answer" || how == "pick" then 1 else 0
      // a non-vote answer must have a proof among its dependencies
      val prove = kind == "answer" && how != "vote"
      Lit(""","deps":[""", () => deps(written, id, kind, how, Vector.empty, needs, prove, want))

  /** a reader whose symbols are all nodes written: a route may name it */
  private def routeable(written: Vector[Written], r: Written): Boolean =
    r.options.nonEmpty && r.options.forall(o => written.exists(_.id == o))

  /** a choice's symbols as a number (its options are numbers, or it has no symbols) */
  private def numeric(d: Written): Boolean =
    d.options.isEmpty || d.options.exists(o => o.trim.toDoubleOption.isDefined)

  /** a route's dependencies: the reader first, then each of its symbols (all written, in any order) */
  private def routeDeps(written: Vector[Written], id: String, kind: String, want: String): Mode =
    val readers = written.filter(routeable(written, _))
    Pick("", readers.map(r => (s""""${r.id}"""", () => routeChoices(written, r, Vector.empty, id, kind, want))))

  private def routeChoices(written: Vector[Written], reader: Written, chosen: Vector[String], id: String, kind: String,
      want: String): Mode =
    val rest = reader.options.filterNot(chosen.contains)
    val lead = ","  // the reader is already written
    val items = rest.map(o => (s"""$lead"$o"""", () => routeChoices(written, reader, chosen :+ o, id, kind, want)))
    val close =
      if rest.isEmpty then
        Vector(("]", () => afterDeps(written, id, kind, "route", reader +: chosen.flatMap(c => written.find(_.id == c)),
          want)))
      else Vector.empty
    Pick("", close ++ items)

  /** the dependencies: earlier ids, each once; at least `min` of them, one a proof when `prove`; a vote's routes
    * independent of each other */
  private def deps(written: Vector[Written], id: String, kind: String, how: String, chosen: Vector[Written], min: Int,
      prove: Boolean, want: String): Mode =
    def independent(d: Written) = chosen.forall(c => !rests(written, d.id, c.id) && !rests(written, c.id, d.id))
    // a vote can still reach its two routes after this choice
    def pairable(d: Written) = chosen.length + 1 >= min || written.exists(e => e.id != d.id &&
      !chosen.exists(_.id == e.id) && (chosen :+ d).forall(c => !rests(written, e.id, c.id) && !rests(written, c.id, e.id)))
    val rest = written.filterNot(s => chosen.exists(_.id == s.id))
      .filter(d => how != "vote" || (independent(d) && pairable(d)))
    val lead = if chosen.isEmpty then "" else ","
    val items = rest.map(d => (s"""$lead"${d.id}"""", () => deps(written, id, kind, how, chosen :+ d, min, prove, want)))
    val close = if chosen.length >= min && (!prove || chosen.exists(_.proof))
      then Vector(("]", () => afterDeps(written, id, kind, how, chosen, want))) else Vector.empty
    Pick("", close ++ items)

  /** the schemas a node may write: any for a step; for the answer the task's kind (a number may come as text - the
    * checker reads it; a word cannot be a number node, a number cannot be a fixed choice) */
  private def schemas(kind: String, want: String): Vector[String] =
    if kind != "answer" then Vector("number\"", "text\"", "choice:")
    else want.takeWhile(_ != '+') match
      case "num" | "ints" => Vector("number\"", "text\"")
      case "str" => Vector("text\"", "choice:")
      case _ => Vector("number\"", "text\"", "choice:")

  private def afterDeps(written: Vector[Written], id: String, kind: String, how: String, deps: Vector[Written],
      want: String): Mode =
    def after(options: Vector[String]): () => Mode = () => afterSchema(written, id, kind, how, deps, want, options)
    // a number out of a choice needs an option that is a number
    val numberOk = !(how == "pick" || how == "vote") || deps.forall(numeric)
    val options = schemas(kind, want).filter(o => o != "number\"" || numberOk).map {
      case "choice:" =>
        ("choice:", () => Options("", s =>
          afterSchema(written, id, kind, how, deps, want, s.split(",").toVector.map(_.trim).filter(_.nonEmpty))))
      case s => (s, after(Vector.empty))
    }
    Lit(""","schema":"""", () => Pick("", options))

  private def afterSchema(written: Vector[Written], id: String, kind: String, how: String, deps: Vector[Written],
      want: String, options: Vector[String]): Mode =
    val done = Written(id, deps.map(_.id), kind == "check" || how == "vote" || deps.exists(_.proof), options)
    val end: () => Mode = () => closeNode(written :+ done, kind, want)
    Lit(""","goal":"""", () => how match
      // a calc's variables are the deps a number can come from: a choice only when its symbols are numbers
      case t if Exact.standard(t).exists(_.language.writing == Writing.Direct) =>
        Expr(deps.filter(d => d.options.isEmpty || numeric(d)).map(_.id), end)
      case "model" => Text(0, 3, end, needLetter = true)
      case t if Exact.standard(t).isDefined => Text(0, 3, end, needLetter = t == "prog" || t == BookSystem.name)
      case BookSystem.name => Text(0, 3, end, needLetter = true)
      case _ => Lit("\"", end))

  private def closeNode(written: Vector[Written], kind: String, want: String): Mode =
    Lit("}", () => if kind == "answer" then Lit("]}", () => End) else Lit(",", () => Node(written, want)))

  /** does `from` rest on `on`, directly or not (the nodes written so far) */
  private def rests(written: Vector[Written], from: String, on: String): Boolean =
    val by = written.map(w => w.id -> w.deps).toMap
    val seen = scala.collection.mutable.Set.empty[String]
    def go(i: String): Boolean = by.getOrElse(i, Vector.empty).exists(d => d == on || (seen.add(d) && go(d)))
    go(from)

  /** two written nodes that do not rest on each other: a vote is possible */
  private def votePossible(written: Vector[Written]): Boolean =
    written.exists(d => written.exists(e => e.id != d.id && !rests(written, d.id, e.id) && !rests(written, e.id, d.id)))

  private case object End extends Mode:
    def next(c: Char): Option[Mode] = None
    override def done = true

/** the constraint of a model's decoding: `text` gives the characters of a token (a vocabulary's entry), `stops` are the
 * tokens that end the text — allowed only when the plan is complete, and the only ones then; `want` is the answer's
 * kind (see `PlanGrammar.start`) */
final class PlanConstraint(text: Int => String, stops: Set[Int], want: String = "") extends Constraint:
  private var mode: PlanGrammar.Mode = PlanGrammar.start(want)
  /** `text` is the caller's to make cheap (the backend decodes each token once): no table of strings a constraint */
  private def chars(t: Int): String = try text(t) catch case _: Exception => ""

  /** the mode after a token's characters, or none */
  private def through(t: Int): Option[PlanGrammar.Mode] =
    val s = chars(t)
    if s.isEmpty then None
    else
      var m: PlanGrammar.Mode = mode
      var i = 0
      var alive = true
      while alive && i < s.length do
        m.next(s.charAt(i)) match
          case Some(n) => m = n
          case None => alive = false
        i += 1
      if alive then Some(m) else None

  def allows(t: Int): Boolean = if stops.contains(t) then mode.done else !mode.done && through(t).isDefined
  def commit(t: Int): Unit = if !stops.contains(t) then through(t).foreach(m => mode = m)
  def complete: Boolean = mode.done
