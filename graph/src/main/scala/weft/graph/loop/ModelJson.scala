package weft.graph.loop

import okay.effects.json.Json

/** THE MODEL AS JSON (specs/loop.md §3): the schema of every problem class, and the codec between `Problem` and JSON.
 * The schema drives the writer's grammar (`Sch` → `G`); `decode` is the other side: a text of the grammar becomes a
 * `Problem`, and what the grammar cannot say (a quantity whose unit okay-calc does not know) is an error in words. */
object ModelJson:
  import Sch.*

  /** the atomic types a writer names for a value whose type is not fixed by the class */
  private val tyName = Enum(Ty.named.keys.toList.sorted)
  private val ask = Sch.obj("what" -> Str, "kind" -> Union("t", List(
    "Quantity" -> Sch.obj("unit" -> Str, "relTolerance" -> Num), "Count" -> Sch.obj(),
    "Index" -> Sch.obj("from" -> Int), "Choice" -> Sch.obj("options" -> Many(Str)),
    "Typed" -> Sch.obj("type" -> tyName))))
  private val unused = Many(Sch.obj("text" -> Str, "why" -> Str))
  private val cell = Sch.obj("row" -> Int, "col" -> Int)

  private def cls(fields: (String, Sch)*): Sch.Obj = Sch.obj((fields.toList ++ List("ask" -> ask, "unused" -> unused))*)

  val schema: Sch.Union = Union("class", List(
    "reaction" -> cls("species" -> Many(Sch.obj("name" -> Str, "molarMass" -> Str, "coefficient" -> Int,
      "side" -> Enum(List("Reactant", "Product")))),
      "reagents" -> Many(Sch.obj("species" -> Str, "amount" -> Str, "purity" -> Num)), "yieldFraction" -> Opt(Num)),
    "circuit" -> cls("parts" -> Many(Sch.obj("name" -> Str, "kind" -> Enum(List("Resistor", "Source")), "value" -> Str,
      "a" -> Str, "b" -> Str)), "ground" -> Str),
    "scheduling" -> cls("jobs" -> Many(Sch.obj("name" -> Str, "hours" -> Str)),
      "precedes" -> Many(Sch.obj("first" -> Str, "then" -> Str)), "workers" -> Int),
    "grid-paths" -> cls("rows" -> Int, "cols" -> Int, "start" -> cell, "goal" -> cell, "blocked" -> Many(cell),
      "rule" -> Union("t", List("Free" -> Sch.obj(), "MaxTurns" -> Sch.obj("turns" -> Int)))),
    "statements" -> cls("people" -> Many(Str), "says" -> Many(Sch.obj("speaker" -> Str,
      "statement" -> Union("t", List("IsKnight" -> Sch.obj("person" -> Str, "knight" -> Bool),
        "ExactlyKnights" -> Sch.obj("count" -> Int)))))),
    "loan" -> cls("principal" -> Str, "rates" -> Many(Sch.obj("fromMonth" -> Int, "annualRate" -> Num)),
      "monthlyPayment" -> Str, "oneOffs" -> Many(Sch.obj("month" -> Int, "amount" -> Str, "afterRegular" -> Bool)),
      "months" -> Int),
    "hashing" -> cls("size" -> Int, "keys" -> Many(Int), "probe" -> Union("t", List("Linear" -> Sch.obj("step" -> Int))),
      "modulus" -> Int),
    "counting" -> cls("length" -> Int, "low" -> Int, "high" -> Int, "constraints" -> Many(Union("t", List(
      "SumIs" -> Sch.obj("total" -> Int), "NoEqualNeighbours" -> Sch.obj(), "Each" -> Sch.obj("min" -> Int, "max" -> Int),
      "Increasing" -> Sch.obj("strict" -> Bool))))),
    "assignment" -> cls("people" -> Many(Str), "items" -> Many(Str),
      "facts" -> Many(Sch.obj("person" -> Str, "item" -> Str, "holds" -> Bool))),
    "subnet" -> cls("address" -> Atom(Ty.Ip), "prefix" -> Int),
    "modpow" -> cls("base" -> Int, "exponent" -> Int, "modulus" -> Int),
    "beam" -> cls("length" -> Str, "load" -> Str, "width" -> Str, "height" -> Str, "modulus" -> Str),
    "projectile" -> cls("speed" -> Str, "angleDegrees" -> Num, "height" -> Str, "gravity" -> Str),
    "memory-hierarchy" -> cls("levels" -> Many(Sch.obj("name" -> Str, "hitRate" -> Num, "time" -> Str)),
      "memory" -> Str),
    "genetics" -> cls("parent1" -> Str, "parent2" -> Str,
      "phenotype" -> Many(Sch.obj("gene" -> Str, "dominant" -> Bool)), "offspring" -> Int, "count" -> Int,
      "atLeast" -> Bool),
    "table" -> cls("columns" -> Many(Sch.obj("name" -> Str, "type" -> tyName)), "rows" -> Many(Many(Str))),
    "other" -> cls("facts" -> Many(Union("type", Ty.named.toList.sortBy(_._1).map((n, ty) =>
        n -> Sch.obj("name" -> Str, "value" -> Opt(Atom(ty)), "words" -> Str)))),
      "links" -> Many(Sch.obj("from" -> Str, "to" -> Str, "relation" -> Str)))))

  /** the grammar of a model's writer */
  def start: SchemaMode = SchemaMode.start(schema)

  // ---- encode -----------------------------------------------------------------------------------------------------

  import Json.{arr, bool, num, obj, str}
  private def many[A](xs: List[A])(f: A => Json): Json = Json.Arr(xs.map(f).toVector)
  private def q(x: Q): Json = str(x.text)
  private def cellJ(c: Cell): Json = obj("row" -> num(c.row), "col" -> num(c.col))
  private def askJ(a: Ask): Json = obj("what" -> str(a.what), "kind" -> (a.kind match
    case AskKind.Quantity(u, t) => obj("t" -> str("Quantity"), "unit" -> str(u), "relTolerance" -> num(t))
    case AskKind.Count => obj("t" -> str("Count"))
    case AskKind.Index(f) => obj("t" -> str("Index"), "from" -> num(f))
    case AskKind.Choice(os) => obj("t" -> str("Choice"), "options" -> many(os)(str))
    case AskKind.Typed(t) => obj("t" -> str("Typed"), "type" -> str(t.name))))
  private def unusedJ(us: List[Unused]): Json = many(us)(u => obj("text" -> str(u.text), "why" -> str(u.why)))
  private def tail(p: Problem): Vector[(String, Json)] = Vector("ask" -> askJ(p.ask), "unused" -> unusedJ(p.unused))

  def encode(p: Problem): Json =
    val head = Vector("class" -> str(p.classId))
    val body: Vector[(String, Json)] = p match
      case r: Reaction => Vector(
        "species" -> many(r.species)(s => obj("name" -> str(s.name), "molarMass" -> q(s.molarMass),
          "coefficient" -> num(s.coefficient), "side" -> str(s.side.toString))),
        "reagents" -> many(r.reagents)(g => obj("species" -> str(g.species), "amount" -> q(g.amount), "purity" -> num(g.purity))),
        "yieldFraction" -> r.yieldFraction.map(num).getOrElse(Json.Null))
      case c: Circuit => Vector(
        "parts" -> many(c.parts)(x => obj("name" -> str(x.name), "kind" -> str(x.kind.toString), "value" -> q(x.value),
          "a" -> str(x.between._1), "b" -> str(x.between._2))), "ground" -> str(c.ground))
      case s: Scheduling => Vector(
        "jobs" -> many(s.jobs)(j => obj("name" -> str(j.name), "hours" -> q(j.hours))),
        "precedes" -> many(s.precedes)((a, b) => obj("first" -> str(a), "then" -> str(b))), "workers" -> num(s.workers))
      case g: GridPaths => Vector("rows" -> num(g.rows), "cols" -> num(g.cols), "start" -> cellJ(g.start),
        "goal" -> cellJ(g.goal), "blocked" -> many(g.blocked)(cellJ),
        "rule" -> (g.rule match
          case PathRule.Free => obj("t" -> str("Free"))
          case PathRule.MaxTurns(t) => obj("t" -> str("MaxTurns"), "turns" -> num(t))))
      case s: Statements => Vector("people" -> many(s.people)(str), "says" -> many(s.says)(x => obj("speaker" -> str(x.speaker),
        "statement" -> (x.statement match
          case Statement.IsKnight(p, k) => obj("t" -> str("IsKnight"), "person" -> str(p), "knight" -> bool(k))
          case Statement.ExactlyKnights(n) => obj("t" -> str("ExactlyKnights"), "count" -> num(n))))))
      case l: Loan => Vector("principal" -> q(l.principal),
        "rates" -> many(l.rates)(r => obj("fromMonth" -> num(r.fromMonth), "annualRate" -> num(r.annualRate))),
        "monthlyPayment" -> q(l.monthlyPayment),
        "oneOffs" -> many(l.oneOffs)(o => obj("month" -> num(o.month), "amount" -> q(o.amount), "afterRegular" -> bool(o.afterRegular))),
        "months" -> num(l.months))
      case h: Hashing => Vector("size" -> num(h.size), "keys" -> many(h.keys)(num(_)),
        "probe" -> (h.probe match { case ProbeRule.Linear(s) => obj("t" -> str("Linear"), "step" -> num(s)) }), "modulus" -> num(h.modulus))
      case c: Counting => Vector("length" -> num(c.length), "low" -> num(c.low), "high" -> num(c.high),
        "constraints" -> many(c.constraints) {
          case Constraint.SumIs(t) => obj("t" -> str("SumIs"), "total" -> num(t))
          case Constraint.NoEqualNeighbours => obj("t" -> str("NoEqualNeighbours"))
          case Constraint.Each(a, b) => obj("t" -> str("Each"), "min" -> num(a), "max" -> num(b))
          case Constraint.Increasing(s) => obj("t" -> str("Increasing"), "strict" -> bool(s)) })
      case a: Assignment => Vector("people" -> many(a.people)(str), "items" -> many(a.items)(str),
        "facts" -> many(a.facts)(f => obj("person" -> str(f.person), "item" -> str(f.item), "holds" -> bool(f.holds))))
      case s: Subnet => Vector("address" -> str(Ip4.show(s.address)), "prefix" -> num(s.prefix))
      case m: ModPow => Vector("base" -> Json.Num(BigDecimal(m.base)), "exponent" -> Json.Num(BigDecimal(m.exponent)),
        "modulus" -> Json.Num(BigDecimal(m.modulus)))
      case b: Beam => Vector("length" -> q(b.length), "load" -> q(b.load), "width" -> q(b.width),
        "height" -> q(b.height), "modulus" -> q(b.modulus))
      case p: Projectile => Vector("speed" -> q(p.speed), "angleDegrees" -> num(p.angleDegrees),
        "height" -> q(p.height), "gravity" -> q(p.gravity))
      case m: MemoryHierarchy => Vector("levels" -> many(m.levels)(l =>
        obj("name" -> str(l.name), "hitRate" -> num(l.hitRate), "time" -> q(l.time))), "memory" -> q(m.memory))
      case g: Genetics => Vector("parent1" -> str(g.parent1), "parent2" -> str(g.parent2),
        "phenotype" -> many(g.phenotype)(t => obj("gene" -> str(t.gene), "dominant" -> bool(t.dominant))),
        "offspring" -> num(g.offspring), "count" -> num(g.count), "atLeast" -> bool(g.atLeast))
      case t: Table => Vector("columns" -> many(t.columns)(c => obj("name" -> str(c.name), "type" -> str(c.ty.name))),
        "rows" -> many(t.rows)(r => many(r)(v => str(v.show))))
      case o: Other => Vector("facts" -> many(o.facts)(f => obj("type" -> str(f.value.fold(Ty.Text)(Val.tyOf).name), "name" -> str(f.name),
        "value" -> f.value.map(v => str(v.show)).getOrElse(Json.Null), "words" -> str(f.words))),
        "links" -> many(o.links)(l => obj("from" -> str(l.from), "to" -> str(l.to), "relation" -> str(l.relation))))
    Json.Obj(head ++ body ++ tail(p))

  // ---- decode -----------------------------------------------------------------------------------------------------

  private final class Bad(msg: String) extends RuntimeException(msg, null, false, false)
  private def bad(msg: String): Nothing = throw Bad(msg)

  private def quantity(path: String, j: Json): Q =
    Q.parse(j.string).getOrElse(bad(s"$path: '${j.string}' is not a number with a unit that is known"))
  private def list[A](j: Json)(f: (Json, Int) => A): List[A] = j.list.toList.zipWithIndex.map((x, i) => f(x, i))
  private def cellOf(j: Json): Cell = Cell(j("row").int, j("col").int)
  private def tag(j: Json): String = j("t").string
  private def namedTy(path: String, name: String): Ty = Ty.named.getOrElse(name, bad(s"$path: '$name' is not a type of data"))
  /** a value of its type from the physical text, or the error at its place */
  private def atom(path: String, ty: Ty, text: String): Val = Ty.read(ty, text).fold(e => bad(s"$path: $e"), identity)
  private def big(j: Json): BigInt = j.render.trim match
    case s if s.matches("-?\\d+") => BigInt(s)
    case s => bad(s"'$s' is not a whole number")

  private def askOf(j: Json): Ask = Ask(j("what").string, j("kind") match
    case k => tag(k) match
      case "Quantity" => AskKind.Quantity(k("unit").string, k("relTolerance").double)
      case "Count" => AskKind.Count
      case "Index" => AskKind.Index(k("from").int)
      case "Choice" => AskKind.Choice(k("options").list.toList.map(_.string))
      case "Typed" => AskKind.Typed(namedTy("ask.kind.type", k("type").string))
      case t => bad(s"ask.kind: unknown variant $t"))

  /** a model's JSON text to a `Problem`; an error says where */
  def decode(text: String): Either[String, Problem] =
    try
      val from = text.indexOf('{'); val to = text.lastIndexOf('}')
      if from < 0 || to < from then Left("no JSON object")
      else Right(decodeJson(Json.fromText(text.substring(from, to + 1))))
    catch
      case b: Bad => Left(b.getMessage)
      case e: Exception => Left(s"not a model: ${e.getMessage}")

  def decodeJson(j: Json): Problem =
    val a = askOf(j("ask"))
    val us = list(j("unused"))((u, _) => Unused(u("text").string, u("why").string))
    j("class").string match
      case "reaction" => Reaction(
        list(j("species"))((s, i) => Species(s("name").string, quantity(s"species[$i].molarMass", s("molarMass")),
          s("coefficient").int, s("side").string match { case "Reactant" => Side.Reactant; case _ => Side.Product })),
        list(j("reagents"))((g, i) => Reagent(g("species").string, quantity(s"reagents[$i].amount", g("amount")), g("purity").double)),
        j.field("yieldFraction").filter(_ != Json.Null).map(_.double), a, us)
      case "circuit" => Circuit(
        list(j("parts"))((p, i) => Part(p("name").string, if p("kind").string == "Source" then PartKind.Source else PartKind.Resistor,
          quantity(s"parts[$i].value", p("value")), (p("a").string, p("b").string))), j("ground").string, a, us)
      case "scheduling" => Scheduling(
        list(j("jobs"))((x, i) => Job(x("name").string, quantity(s"jobs[$i].hours", x("hours")))),
        list(j("precedes"))((x, _) => (x("first").string, x("then").string)), j("workers").int, a, us)
      case "grid-paths" => GridPaths(j("rows").int, j("cols").int, cellOf(j("start")), cellOf(j("goal")),
        list(j("blocked"))((c, _) => cellOf(c)),
        j("rule") match
          case r => tag(r) match
            case "MaxTurns" => PathRule.MaxTurns(r("turns").int)
            case _ => PathRule.Free,
        a, us)
      case "statements" => Statements(j("people").list.toList.map(_.string),
        list(j("says"))((s, _) => Says(s("speaker").string, s("statement") match
          case st => tag(st) match
            case "IsKnight" => Statement.IsKnight(st("person").string, st("knight").boolean)
            case "ExactlyKnights" => Statement.ExactlyKnights(st("count").int)
            case t => bad(s"says: unknown statement $t"))), a, us)
      case "loan" => Loan(quantity("principal", j("principal")),
        list(j("rates"))((r, _) => RateSpan(r("fromMonth").int, r("annualRate").double)),
        quantity("monthlyPayment", j("monthlyPayment")),
        list(j("oneOffs"))((o, i) => OneOff(o("month").int, quantity(s"oneOffs[$i].amount", o("amount")), o("afterRegular").boolean)),
        j("months").int, a, us)
      case "hashing" => Hashing(j("size").int, j("keys").list.toList.map(_.int),
        ProbeRule.Linear(j("probe")("step").int), j("modulus").int, a, us)
      case "counting" => Counting(j("length").int, j("low").int, j("high").int,
        list(j("constraints"))((c, _) => tag(c) match
          case "SumIs" => Constraint.SumIs(c("total").int)
          case "NoEqualNeighbours" => Constraint.NoEqualNeighbours
          case "Each" => Constraint.Each(c("min").int, c("max").int)
          case "Increasing" => Constraint.Increasing(c("strict").boolean)
          case t => bad(s"constraints: unknown $t")), a, us)
      case "assignment" => Assignment(j("people").list.toList.map(_.string), j("items").list.toList.map(_.string),
        list(j("facts"))((f, _) => Holds(f("person").string, f("item").string, f("holds").boolean)), a, us)
      case "subnet" => Subnet(atom("address", Ty.Ip, j("address").string) match { case Val.VIp(x) => x; case _ => 0L }, j("prefix").int, a, us)
      case "modpow" => ModPow(big(j("base")), big(j("exponent")), big(j("modulus")), a, us)
      case "beam" => Beam(quantity("length", j("length")), quantity("load", j("load")),
        quantity("width", j("width")), quantity("height", j("height")), quantity("modulus", j("modulus")), a, us)
      case "projectile" => Projectile(quantity("speed", j("speed")), j("angleDegrees").double,
        quantity("height", j("height")), quantity("gravity", j("gravity")), a, us)
      case "memory-hierarchy" => MemoryHierarchy(list(j("levels"))((l, i) =>
        Level(l("name").string, l("hitRate").double, quantity(s"levels[$i].time", l("time")))),
        quantity("memory", j("memory")), a, us)
      case "genetics" => Genetics(j("parent1").string, j("parent2").string,
        list(j("phenotype"))((t, _) => Trait(t("gene").string, t("dominant").boolean)), j("offspring").int,
        j("count").int, j("atLeast").boolean, a, us)
      case "table" =>
        val cols = list(j("columns"))((c, i) => Column(c("name").string, namedTy(s"columns[$i].type", c("type").string)))
        Table(cols, list(j("rows"))((r, i) => r.list.toList.zipWithIndex.map((v, k) =>
          atom(s"rows[$i][$k]", cols.lift(k).fold(Ty.Text)(_.ty), v.string))), a, us)
      case "other" => Other(
        list(j("facts"))((f, i) => Fact(f("name").string,
          f.field("value").filter(_ != Json.Null).map(v => atom(s"facts[$i].value", namedTy(s"facts[$i].type", f("type").string), v.string)),
          f("words").string)),
        list(j("links"))((l, _) => Link(l("from").string, l("to").string, l("relation").string)), a, us)
      case c => bad(s"class: unknown problem class $c")
