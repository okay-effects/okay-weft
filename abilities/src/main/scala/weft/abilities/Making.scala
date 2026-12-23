package weft.abilities

import okay.effects.json.Json
import weft.graph.loop.{Plain, Ty}

/** THE MODEL'S PART IN CALCULATORS OF ITS OWN: it writes one for a question, and fills one's inputs from a message. What
 * it writes is judged by `Made.wrong`, by a second formula it writes without seeing the first, and by the examples; only
 * what passes all of them is kept. */
final class Making(catalogue: Catalogue, reply: Abilities.Typed, taken: Set[String]):
  import Json.Str
  private def message(role: String, content: String) = Json.obj("role" -> Str(role), "content" -> Str(content))
  private def ask(ty: Ty, messages: Json*): Json =
    scala.util.Try(Json.fromText(reply(messages.toVector, ty))).getOrElse(Json.obj())

  /** a calculator for a question no other takes; `answer`: the right one, when somebody knows it */
  def make(question: String, answer: Option[String]): Either[String, Made] =
    def attempt(n: Int, before: Vector[Json]): Either[String, Made] =
      val said = ask(Making.entry, (message("system", Making.writing) +: message("user", question) +: before)*)
      val made = Made.read(said).copy(confirmed = None, suspended = None, cases = Vector.empty)
      judged(made, question, answer) match
        case Left(why) if n < 3 => attempt(n + 1, Vector(message("assistant", said.render),
          message("user", s"It was refused: $why. Write the whole calculator again.")))
        case other => other
    attempt(1, Vector.empty)

  private def judged(m: Made, question: String, answer: Option[String]): Either[String, Made] =
    val wrong = Made.wrong(m, question, taken ++ catalogue.all.map(_.name))
    if wrong.nonEmpty then Left(wrong.mkString("; "))
    else catalogue.usable.find(Made.equal(_, m)) match
      case Some(known) => Right(known)
      case None =>
        val apart = derived(m, question, 1, Vector.empty)
        if Made.wrong(apart, question, Set.empty).nonEmpty || !Made.same(m, apart) then
          Left(s"a formula written apart gives other values: ${apart.formula}, not ${m.formula}")
        else
          for
            values <- filled(m, question)
            got <- m.answer(values._1, values._2)
            _ <- answer.filterNot(Making.agree(_, got)).fold[Either[String, Unit]](Right(()))(a =>
              Left(s"it gives $got for the question, and the answer is $a"))
          yield m.copy(cases = Vector(Case(question, values._1, answer.getOrElse(""))))

  /** the formula written by one who has not seen the first. It is told what code has against it, never that the two
   * differ: it would write what is wanted */
  private def derived(m: Made, question: String, n: Int, before: Vector[Json]): Made =
    val said = ask(Making.formula, (Vector(message("system", Making.deriving), message("user",
      s"${m.about}\nInputs:\n${m.inputs.map("- " + _.told).mkString("\n")}\nResult: ${m.output.told}")) ++ before)*)
    val apart = m.copy(formula = said.field("formula").collect { case Str(s) => s }.getOrElse(""))
    val wrong = Made.wrong(apart, question, Set.empty)
    if wrong.isEmpty || n == 2 then apart
    else derived(m, question, n + 1, Vector(message("assistant", said.render),
      message("user", s"It was refused: ${wrong.mkString("; ")}. Write the formula again.")))

  /** the inputs as a message states them, and the unit it asks the answer in. Every number is the message's, and every
   * number of the message is an input: a condition left over is one the calculator knows nothing of */
  def filled(m: Made, text: String): Either[String, (Vector[(String, String)], String)] =
    val ty = Ty.Record(m.inputs.map(p => p.name -> Ty.Text).toList :+ (Making.unitOf -> Ty.Text))
    val said = ask(ty, message("system", Making.filling(m)), message("user", text))
    val values = m.inputs.map(p => p.name -> said.field(p.name).collect { case Str(s) => s.trim }.getOrElse(""))
    val stated = Programs.stated(text) ++ Making.words(text)
    // "m/s^2" and "cm2" have a digit of their own: a value's number is its first
    val first = values.map((_, v) => Making.leading(v))
    val missing = values.zip(first).collect { case (v, None) => v }
    val invented = first.flatten.filterNot(stated)
    val left = Programs.numbers(Making.unpowered(Plain.figures(text))) -- first.flatten
    if missing.nonEmpty then Left(missing.map((n, v) => s"$n: '$v'").mkString("not found in the message: ", ", ", ""))
    else if invented.nonEmpty then Left(s"the message does not state ${invented.mkString(", ")}")
    else if left.nonEmpty then Left(s"the message also states ${left.toVector.sorted.mkString(", ")}, which " +
      s"${m.name} has no place for")
    else Right((values, said.field(Making.unitOf).collect { case Str(s) => s.trim }.getOrElse("")))

  /** a message answered by a calculator made before */
  def solve(m: Made, text: String): Reply =
    (for v <- filled(m, text); a <- m.answer(v._1, v._2) yield (v._1, a)).fold(Reply.Cannot(_), (values, a) =>
      Reply.Answered(s"${m.name}; ${values.map((k, v) => s"$k: $v").mkString("; ")}; asked: ${m.output.means}",
        Vector(s"${m.output.name} = ${m.formula}"), a, m.sure))

object Making:
  private val unitOf = "unit_of_answer"

  val areas = List("motion", "mechanics", "fluids", "heat", "electricity", "waves", "chemistry", "biology", "geometry",
    "statistics", "finance", "business", "computing", "everyday", "other")
  private val place = List("name" -> Ty.Text, "means" -> Ty.Text, "unit" -> Ty.Text)
  private[abilities] val entry: Ty = Ty.Record(List("name" -> Ty.Text, "area" -> Ty.Enum(areas), "about" -> Ty.Text,
    "inputs" -> Ty.Many(Ty.Record(place)), "output" -> Ty.Record(place), "formula" -> Ty.Text))
  private[abilities] val formula: Ty = Ty.Record(List("formula" -> Ty.Text))

  private val language = "The formula has the inputs' names, + - * / ^, parentheses, sqrt, sin, cos, tan, asin, acos, " +
    "atan (radians), ln, log10, exp, abs, min, max, pi. No `=`, no function of your own. It is computed in SI units " +
    "whatever units the values come in, so it has no factor that converts units (no 60, 100, 1000, 3600). A physical constant is written with " +
    "its unit: 9.81[m/s^2]. "

  val writing: String =
    "You write a CALCULATOR for a kind of question, given one question of that kind. It is a formula with named inputs " +
      "and will be used for other questions with other values, so it holds none of this question's values.\n" +
      "name: two or three plain words with hyphens, what comes out first (kinetic-energy).\n" +
      "about: one line for somebody who chooses among calculators: what comes out, from which given data. No symbols, " +
      "no example.\n" +
      "inputs: EVERY value the question states, a constant it states too, each with a plain lower-case name, what it " +
      "means and its unit in SI symbols (m, kg, s, N, J, W, Pa, V, A, ohm, K, mol, m/s, kg/m^3). The unit is empty for " +
      "a plain number, a count, a percent (6% comes as 0.06), a number of years or months in a formula of money; it is " +
      "`money` for an amount of money.\n" +
      "output: the one value asked, the same way.\n" + language + "Reply with JSON only."
  val deriving: String =
    "You are told what is given and what is wanted. Derive the formula for the result from the law behind it, carefully: " +
      "every factor, every exponent. " + language + "Reply with JSON only, the formula alone under \"formula\"."
  def filling(m: Made): String =
    s"You copy values out of a message into the inputs of a calculator: ${m.about}. Inputs:\n" +
      m.inputs.map("- " + _.told).mkString("\n") + "\nWrite each value with the number and the unit the message writes, " +
      "never converted (`95 km/h`, `12 min`); the unit in Latin symbols whatever the message's language. A plain number " +
      "or money has the number alone, in digits also when the message has a word (four: 4); a percent keeps its %. Write `none` for an input the message does not state.\n" +
      s"$unitOf: the unit the message asks the answer in, in Latin symbols, or empty when it names none.\nReply with " +
      // as the grammar writes it, with no spaces: a model that expected one wrote ":" for a value
      "JSON only, in one line without spaces around the marks: " +
      m.inputs.map(p => s"\"${p.name}\":\"${shape(p)}\"").mkString("{", ",", s",\"$unitOf\":\"\"}") +
      " (the values here only show the form)."

  private def shape(p: Place) = if p.unit.isEmpty || Plain.isMoney(p.unit) then "0" else s"0 ${p.unit}"

  /** the number a value begins with, "$187.40" too, as `Programs.numbers` writes it */
  private[abilities] def leading(value: String): Option[String] =
    val plain = raw"[1-9]\d{0,2}(?:,\d{3})+".r.replaceAllIn(Plain.figures(value), _.matched.replace(",", ""))
    raw"\d+(?:\.\d+)?".r.findFirstIn(plain).flatMap(Programs.numbers(_).headOption)

  /** the numbers a message says in words */
  private def words(text: String): Set[String] =
    (weft.graph.loop.Validate.numbers(text) ++ Plain.said(text)).map(_.bigDecimal.stripTrailingZeros.toPlainString)

  /** "9.81 m/s^2", "20 cm2": the digit is the unit's */
  private[abilities] def unpowered(s: String): String =
    raw"(m|s|м|с)(\^-?\d|[23²³])".r.replaceAllIn(s, _.group(1))

  /** two answers in words with one value: the first number of each, to the digits given */
  private[abilities] def agree(right: String, got: String): Boolean =
    def number(s: String) = raw"-?\d+(?:\.\d+)?".r.findFirstIn(Plain.figures(s)).map(BigDecimal(_))
    (number(right), number(got)) match
      case (Some(a), Some(b)) => (a - b).abs <= a.abs * BigDecimal("0.01")
      case _ => false
