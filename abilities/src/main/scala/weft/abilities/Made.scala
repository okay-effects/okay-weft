package weft.abilities

import okay.calc.{Dim, Expr, Rational, Units}
import okay.effects.json.Json
import weft.graph.loop.{Plain, Q}

import java.nio.file.{Files, Path}

/** a value that goes in or comes out: its name in the formula, what it is, its unit ("" a plain number, "money") */
final case class Place(name: String, means: String, unit: String):
  def dim: Option[Dim] = if Plain.isMoney(unit) then Some(Dim.none) else Units.parse(Plain.units(unit)).map(_.dim)
  def told: String = s"$name: $means${if unit.isEmpty then ", a plain number" else s", in $unit"}"

/** a question answered: the values as they were read, and the answer when somebody who knows gave it */
final case class Case(question: String, values: Vector[(String, String)], answer: String)

/** A CALCULATOR THE MODEL MADE (specs/abilities.md §4.1): the formula alone, its inputs typed. Data, so it is checked
 * once, shown to a person, compared with others, and never carries the numbers of the question it was made for.
 *
 * `confirmed`: the definition a person said is right, itself and not a mark: a changed one is no longer confirmed. */
final case class Made(name: String, area: String, about: String, inputs: Vector[Place], output: Place, formula: String,
    cases: Vector[Case] = Vector.empty, confirmed: Option[String] = None, suspended: Option[String] = None):
  import Made.*

  /** what a person's word is about */
  def definition: String = s"${output.told} = $formula; ${inputs.map(_.told).mkString("; ")}"
  /** all a person needs to judge it: the formula, what goes in, the question it was made for with what it gives */
  def shown: String = (Vector(about, definition) ++ cases.map(c => s"example: ${c.question}\n  " +
    s"${c.values.map((k, v) => s"$k = $v").mkString(", ")} gives ${answer(c.values).merge}") ++
    suspended.map(why => s"SUSPENDED: $why")).mkString("\n")
  def state: State =
    if suspended.nonEmpty then State.Suspended
    else if confirmed.contains(definition) then State.Confirmed else State.Provisional
  def sure: Sure = if state == State.Confirmed then Sure.Read else Sure.Provisional

  /** a sign okay-calc does not know is an error here: there it was passed over */
  def expr: Either[String, Expr] = formula.find(c => !(c.isLetterOrDigit || "_.+-*/^(),[]° ".contains(c)))
    .toLeft(()).left.map(c => s"'$c' is no sign of a formula").flatMap(_ => Expr.parse(formula))

  /** the formula on values in SI units: the answer in SI units */
  def apply(values: Map[String, Rational]): Either[String, Rational] = expr.flatMap(Expr.eval(_, values)).map(_._1)

  /** the answer for values as a text states them ("95 km/h"), in `unit` when it is one of the output's kind */
  def answer(said: Vector[(String, String)], unit: String = ""): Either[String, String] =
    val read = inputs.map(p => said.find(_._1 == p.name).map(_._2).toRight(s"${p.name} is not stated")
      .flatMap(v => value(v, p).toRight(s"'$v' is no ${p.means} in ${if p.unit.isEmpty then "a number" else p.unit}"))
      .map(p.name -> _))
    val values = read.collect { case Right(v) => v }.toMap
    read.collectFirst { case Left(why) => why }.toLeft(values).flatMap(apply).map { v =>
      val in = Vector(Plain.units(unit), output.unit).find(u => u.nonEmpty && !Plain.isMoney(u) &&
        output.dim.exists(d => Units.parse(u).exists(_.dim == d))).flatMap(Units.parse)
      in.fold(v.show(6))(u => s"${(v / u.scale).show(6)} ${u.name}") }

object Made:
  enum State:
    /** checked by code only: used, and said to be unconfirmed */
    case Provisional
    /** a person said it is right */
    case Confirmed
    /** a result of it was said to be wrong: not used */
    case Suspended

  /** a value as a text writes it, in SI units */
  def value(text: String, at: Place): Option[Rational] =
    val t = Plain.figures(text.trim)
    val percent = raw"(-?\d+(?:\.\d+)?)\s*%".r
    t match
      case percent(n) => Rational.parse(n).filter(_ => at.dim.exists(_.isNone)).map(_ / Rational(100))
      case _ => Q.parse(t).filter(q => at.dim.contains(q.dim)).map(_.quantity.value)

  /** inputs of the same kinds, other values each time: far from 0, 1 and each other, where wrong formulas agree */
  private def samples(places: Vector[Place]): Vector[Map[String, Rational]] =
    val primes = Vector(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53)
    Vector.tabulate(12)(k => places.zipWithIndex.map((p, i) =>
      // small ones too: a chance or a rate is below one, and a formula may have no value above it
      p.name -> Rational(primes((k * 5 + i * 3) % 16), if k % 2 == 0 then primes((k * 3 + i * 7 + 1) % 16) * 60 else 1))
      .toMap)

  /** whether two formulas over the same names give the same: on most samples both have a value, and it is one value */
  def same(a: Made, b: Made): Boolean =
    val both = samples(a.inputs).map(s => (a(s), b(s))).collect { case (Right(x), Right(y)) => (x, y) }
    both.size >= 4 && both.forall { (x, y) =>
      val (p, q) = (x.toBigDecimal, y.toBigDecimal)
      (p - q).abs <= (p.abs max q.abs) * BigDecimal("1e-9") }

  /** the same calculator under other names: the kinds of inputs and output are one, and the values, in some order */
  def equal(a: Made, b: Made): Boolean =
    a.inputs.size == b.inputs.size && a.inputs.size <= 6 && a.output.dim == b.output.dim &&
      b.inputs.permutations.exists { order =>
        a.inputs.zip(order).forall((x, y) => x.dim == y.dim) && {
          val names = order.map(_.name).zip(a.inputs.map(_.name)).toMap
          val renamed = samples(a.inputs).map(s => (a(s), b(order.map(p => p.name -> s(names(p.name))).toMap)))
          val both = renamed.collect { case (Right(x), Right(y)) => (x.toBigDecimal, y.toBigDecimal) }
          both.size >= 4 && both.forall((p, q) => (p - q).abs <= (p.abs max q.abs) * BigDecimal("1e-9")) } }

  /** WHAT CODE CAN SAY AGAINST A CALCULATOR, no model asked. `taken`: names in use; `question`: what it was made for */
  def wrong(m: Made, question: String, taken: Set[String]): Vector[String] =
    val names = m.inputs.map(_.name)
    val units = (m.inputs :+ m.output).filter(_.dim.isEmpty).map(p => s"the unit '${p.unit}' of ${p.name} is not known")
    val basic =
      Option.when(!m.name.matches("[a-z][a-z0-9-]{2,30}"))(
        "the name is two or three plain words with hyphens").toVector ++
        Option.when(taken(m.name))(s"the name ${m.name} is taken") ++
        Option.when(m.about.trim.length < 10 || m.about.length > 160 || m.about.exists(_ == '\n'))(
          "`about` is one line that says what comes out, from which data") ++
        Option.when(names.isEmpty || names.size > 8)("a calculator has one to eight inputs") ++
        Option.when(names.distinct.size != names.size)("two inputs have one name") ++
        names.filterNot(_.matches("[a-z][a-z0-9_]*")).map(n => s"'$n' is no plain name of an input") ++
        names.filter(Expr.constants).map(n => s"'$n' is a constant's name") ++ units
    if basic.nonEmpty then basic
    else m.expr match
      case Left(why) => Vector(s"the formula does not parse: $why")
      case Right(e) =>
        val used = e.vars.toSet
        val stated = Programs.stated(question) -- Set("0", "1", "2")
        // a number of the question inside the formula would be its answer to that question only
        val fixed = Programs.numbers(m.formula).intersect(stated).toVector.sorted
        (used -- names).toVector.sorted.map(n => s"'$n' in the formula is no input") ++
          names.filterNot(used).map(n => s"the input '$n' is not in the formula") ++
          // 1000 between W and kW, 3600 between h and s, 100 of a percent: done to the values before the formula, so
          // in it they are done twice; both formulas had them, and units cannot tell
          Programs.numbers(m.formula).intersect(converting).toVector.sorted.map(n => s"the formula holds $n: values " +
            "come in SI units and percents as fractions already, so it converts nothing") ++
          fixed.map(n => s"the formula holds $n, a value of the question: make it an input") ++
          (Expr.dim(e, m.inputs.map(p => p.name -> p.dim.get).toMap) match
            case Left(why) => Vector(s"the units do not fit: $why")
            case Right(d) if !m.output.dim.contains(d) => Vector(s"the formula gives $d, not ${m.output.unit}")
            case _ => Vector.empty) ++
          Option.when(used == names.toSet && samples(m.inputs).count(s => m(s).isRight) < 4)(
            "the formula has no value for most inputs")

  private val converting = Set("60", "100", "1000", "3600", "60000", "86400", "1000000", "3600000")

  // --- as data

  private def str(s: String) = Json.Str(s)
  private def place(p: Place) = Json.obj("name" -> str(p.name), "means" -> str(p.means), "unit" -> str(p.unit))
  def json(m: Made): Json = Json.obj(Vector("name" -> str(m.name), "area" -> str(m.area), "about" -> str(m.about),
    "inputs" -> Json.Arr(m.inputs.map(place)), "output" -> place(m.output), "formula" -> str(m.formula),
    "cases" -> Json.Arr(m.cases.map(c => Json.obj("question" -> str(c.question), "values" ->
      Json.Obj(c.values.map((k, v) => k -> str(v))), "answer" -> str(c.answer),
      // worked out anew at each writing, for who shows the file to a person (okay-mlx's panel)
      "gives" -> str(m.answer(c.values).merge))))) ++
    m.confirmed.map("confirmed" -> str(_)) ++ m.suspended.map("suspended" -> str(_))*)

  private def text(j: Json, key: String) = j.field(key).collect { case Json.Str(s) => s.trim }.getOrElse("")
  private def place(j: Json, name: String = "") =
    Place(Some(text(j, "name")).filter(_.nonEmpty).getOrElse(name), text(j, "means"), unit(text(j, "unit")))
  /** a plain number's unit is said in many ways */
  private def unit(u: String) =
    if Set("1", "none", "number", "a plain number", "dimensionless", "%", "percent", "count", "-")(
      u.toLowerCase) then ""
    else if Plain.isMoney(u) then "money" else u
  def read(j: Json): Made = Made(text(j, "name"), text(j, "area"), text(j, "about"),
    j.field("inputs").toVector.flatMap(_.list).map(place(_)), j.field("output").fold(Place("result", "", ""))(
      place(_, "result")), text(j, "formula"),
    j.field("cases").toVector.flatMap(_.list).map(c => Case(text(c, "question"),
      c.field("values").collect { case Json.Obj(fs) => fs.toVector.collect { case (k, Json.Str(v)) => k -> v } }
        .getOrElse(Vector.empty), text(c, "answer"))),
    j.field("confirmed").collect { case Json.Str(s) => s }, j.field("suspended").collect { case Json.Str(s) => s })

/** THE CATALOGUE: the calculators made, a file each. A person's side of it (`confirm`) is no tool of a model */
final class Catalogue(root: Path):
  private val dir = root.resolve("calculators")
  private def path(name: String) = dir.resolve(s"$name.json")

  def all: Vector[Made] =
    if !Files.isDirectory(dir) then Vector.empty
    else
      val s = Files.list(dir)
      val files = try s.toArray.toVector.map(_.toString).filter(_.endsWith(".json")).sorted finally s.close()
      // one that cannot be read is no calculator; the others are
      files.flatMap(f => scala.util.Try(Made.read(Json.fromText(Files.readString(Path.of(f))))).toOption)
  def find(name: String): Option[Made] = all.find(_.name == name)
  def usable: Vector[Made] = all.filter(_.state != Made.State.Suspended)

  /** written beside and moved in place: another process never reads half of it */
  def put(m: Made): Unit =
    Files.createDirectories(dir)
    val beside = dir.resolve(s"${m.name}.${System.nanoTime}-${scala.util.Random.nextInt(1 << 30)}.tmp")
    Files.writeString(beside, Made.json(m).render)
    Files.move(beside, path(m.name), java.nio.file.StandardCopyOption.REPLACE_EXISTING)

  def confirm(name: String): Option[Made] =
    find(name).map(m => m.copy(confirmed = Some(m.definition), suspended = None)).map { m => put(m); m }
  def suspend(name: String, why: String): Option[Made] =
    find(name).map(_.copy(suspended = Some(why), confirmed = None)).map { m => put(m); m }

  /** taken out of the catalogue: its file goes to `removed/`, from where a person can put it back */
  def remove(name: String): Boolean = find(name).exists { m =>
    val removed = Files.createDirectories(dir.resolve("removed"))
    Files.move(path(m.name), removed.resolve(s"${m.name}.json"), java.nio.file.StandardCopyOption.REPLACE_EXISTING)
    true }

/** ALL THAT WAS TAUGHT AND A PERSON'S SIDE OF IT: relations from examples and calculators. `confirm` is no tool:
 * said in a chat it may be somebody else's text, so it is given outside of one, on the gateway's command line */
final class Taught(root: Path):
  val catalogue = Catalogue(root)
  private val file = root.resolve("unconfirmed.txt")

  /** the relations taught and not confirmed by a person, `domain/word` */
  def unconfirmed: Vector[String] = lines(file)
  private[abilities] def mark(all: Vector[String]): Unit = write(file, all)
  private def lines(f: Path): Vector[String] =
    if Files.exists(f) then Files.readString(f).linesIterator.map(_.trim).filter(_.nonEmpty).toVector else Vector.empty
  private def write(f: Path, all: Vector[String]): Unit =
    Files.createDirectories(root)
    Files.writeString(f, all.distinct.map(_ + "\n").mkString)

  /** the calculators that were not made, switched off by a person: solvers and domains, a name a line in `off.txt` */
  def off: Set[String] = lines(switched).toSet
  private val switched = root.resolve("off.txt")
  def switch(name: String, on: Boolean): Unit =
    write(switched, lines(switched).filterNot(_ == name) ++ Option.when(!on)(name))

  /** what waits for a person's word: its name, and what the word is about */
  def waiting: Vector[(String, String)] = unconfirmed.map(_ -> "a relation taught from examples") ++
    catalogue.all.filter(_.state != Made.State.Confirmed).map(m => m.name -> m.shown)

  def confirm(name: String): String =
    if unconfirmed.contains(name) then { mark(unconfirmed.filterNot(_ == name)); s"confirmed: $name" }
    else catalogue.confirm(name).fold(s"nothing taught waits under $name")(_ => s"confirmed: $name")

  /** a result of it was said to be wrong: not used from now on. Anybody may: it only takes away */
  def suspend(name: String, why: String): String =
    catalogue.suspend(name, why).fold(s"no calculator made here is called $name")(_ => s"not used any more: $name")

  /** a calculator on values a person gives, before a word about it: exact, no model asked */
  def attempt(name: String, values: Vector[(String, String)]): Either[String, String] =
    catalogue.find(name).toRight(s"no calculator made here is called $name").flatMap(_.answer(values))
