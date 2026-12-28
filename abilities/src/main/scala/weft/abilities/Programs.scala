package weft.abilities

import okay.effects.json.Json
import weft.graph.Prog

/**
 * A PROGRAM RUN EXACTLY (`weft.graph.Prog`: the part of Python a computation needs; no files, no network, a budget
 * of steps). Two ways to have one: it is IN the message, and then no model copies it; or a model WRITES a short one for the
 * data of the message, and then the program is told with what it gave, for that is how the message was understood.
 */
object Programs:
  import Prog.{Trace, show}

  /** the first program given in a text, fenced, that runs; none, or why it was not run exactly */
  def inside(text: String): Option[Trace] =
    fenced(text, Set("", "python", "py", "python3")).iterator.map(run).collectFirst { case Right(t) => t }

  /** a program run; one that shows nothing (only definitions) is no answer */
  def run(source: String): Either[String, Trace] = Prog.trace(source).filterOrElse(
    t => t.printed.nonEmpty || t.value.isDefined || t.names.nonEmpty, "it computes nothing that can be seen: print it")

  def fenced(text: String, tags: Set[String]): Vector[String] =
    "(?s)```([A-Za-z0-9_+-]*)[ \\t]*\\n(.*?)```".r.findAllMatchIn(text)
      .collect { case m if tags(m.group(1).toLowerCase) => m.group(2) }.toVector

  /** everything a run shows that a question can be about: what to call it, its value */
  def values(t: Trace): Vector[(String, String)] =
    (Option.when(t.printed.nonEmpty)("printed" -> t.printed) ++
      t.names.map((n, v) => n -> show(v)) ++ t.passes.map((l, n) => s"passes of `$l`" -> n.toString)).toVector

  /** a run told, in lines */
  def told(t: Trace): Vector[String] =
    val held = t.names.map((n, v) => s"$n = ${cut(show(v), 200)}")
    val passes = t.passes.map((l, n) => s"`$l` went round $n times")
    (Option.when(t.printed.nonEmpty)(s"PRINTED: ${cut(t.printed, 2000)}") ++
      Option.when(held.nonEmpty)(held.mkString("AT THE END: ", ", ", "")) ++
      Option.when(passes.nonEmpty)(passes.mkString("LOOPS: ", ", ", "")) ++
      t.value.filter(_ => t.printed.isEmpty && held.isEmpty).map(v => s"VALUE: ${cut(show(v), 2000)}")).toVector

  private def cut(s: String, most: Int) = if s.length <= most then s else s.take(most) + s"… (${s.length} characters)"

  private val asking: String =
    "You write one short Python program that computes, from the data in a message, the values that help to answer it. " +
      "It is run, not you: never write a result yourself. Take every number from the message as it is written there, " +
      "with every condition on it (a limit, an exception, a unit). Every number of the program that is not in the " +
      "message, but a known fact or a unit, is a mistake: where the message gives no number (how large the windows " +
      "are, how much is lost), nothing is added or taken off for it. Print each value with its name and unit: " +
      "print(\"total wait, s:\", total). At most eight prints. No input, no files, no imports but math, itertools " +
      "and datetime. Answer with the program in one ```python block and nothing else. If the message gives nothing to " +
      "compute from, answer only: NONE"

  /** a program written for a message and run; one that fails is written once more, told why. So is one that gives a
   * name a value nobody stated (`windows = 3.5`: a room's walls less windows of no stated size), and the second is taken
   * if it assumes less. Told to write again for ANY number of its own, it made right programs wrong */
  def written(text: String, write: (Vector[Json], Int) => String): Option[Reply.Partly] =
    def message(role: String, content: String) = Json.obj("role" -> Json.Str(role), "content" -> Json.Str(content))
    val told = stated(text)
    final case class Ran(source: String, trace: Trace, said: String):
      val assumed: Vector[String] = Programs.assumed(source, told)
    def attempt(n: Int, before: Vector[Json]): Either[(String, String), Ran] =
      val said = write(message("system", asking) +: message("user", text) +: before, n)
      fenced(said + "\n```", Set("", "python", "py", "python3")).headOption.toRight(said -> "").flatMap { source =>
        run(source).filterOrElse(_.printed.nonEmpty, "it prints nothing").map(Ran(source, _, said))
          .left.map(said -> _) }
    def again(said: String, why: String) =
      attempt(2, Vector(message("assistant", said), message("user", s"$why Write it again.")))
    val ran = attempt(1, Vector.empty) match
      case Left((_, "")) => None
      case Left((said, why)) => again(said, s"It failed: $why.").toOption
      case Right(first) if first.assumed.nonEmpty =>
        again(first.said, s"The message does not state ${first.assumed.mkString(", ")}. A known fact stays. What " +
          "follows from the message is computed from its numbers; for what it gives no number, nothing is added " +
          "or taken off.")
          .toOption.filter(_.assumed.size < first.assumed.size).orElse(Some(first))
      case Right(first) => Some(first)
    ran.map { p =>
      val (known, made) = (numbers(p.source) -- told -- factors).toVector.sorted.partition(constants.contains)
      Reply.Partly("a program written for this message was run exactly:\n" + p.source.trim,
        s"PRINTED: ${cut(p.trace.printed, 2000)}" +: (known.map(c => s"Taken as known: ${constants(c)}") ++
          Option.when(made.nonEmpty)(s"The program has numbers the message does not state: ${made.mkString(", ")}")),
        Sure.Read)
    }

  /** the names a program gives a number that is neither stated nor known: `name = 3.5`, as it is written there */
  private[abilities] def assumed(source: String, stated: Set[String]): Vector[String] =
    "(?m)^[ \\t]*([A-Za-z_][A-Za-z_0-9]*) *= *(\\d+(?:\\.\\d+)?(?:[eE][+-]?\\d{1,3})?)[ \\t]*(?:#.*)?$".r
      .findAllMatchIn(source)
      .filter { m => val n = plain(m.group(2)); !stated(n) && !factors(n) && !constants.contains(n) }
      .map(m => s"${m.group(1)} = ${m.group(2)}").toVector.distinct

  /** what a formula takes that no message states, by value. Told of as numbers the message does not state, they had the
   * model compute all of it once more by hand (a satellite's period: 8 s, the same minutes) */
  private val constants: Map[String, String] = List(
    "the gravitational constant" -> "6.67e-11 6.674e-11 6.6743e-11",
    "the speed of light" -> "3e8 2.998e8 299792458",
    "Planck's constant" -> "6.626e-34 6.62607e-34 6.62607015e-34",
    "Avogadro's number" -> "6.022e23 6.02214076e23",
    "the gas constant" -> "8.31 8.314 8.3145 8.314462618",
    "Boltzmann's constant" -> "1.38e-23 1.381e-23 1.380649e-23",
    "the charge of an electron" -> "1.6e-19 1.602e-19 1.602176634e-19",
    "the gravity of the Earth" -> "9.8 9.81 9.80665",
    "0 °C in kelvins" -> "273.15").flatMap((name, values) => values.split(' ').map(v => plain(v) -> s"$name, $v")).toMap
  /** seconds, minutes and hours, per cent, thousands: units turned one into another */
  private val factors = Set("60", "3600", "86400", "24", "100", "1000", "3.6").map(plain)

  private[abilities] def numbers(s: String): Set[String] =
    // a name's digits (`x1`) are taken with the name: Scala Native's regular expressions have no look-behind
    "[A-Za-z_][A-Za-z_0-9]*|\\d+(?:\\.\\d+)?(?:[eE][+-]?\\d{1,3})?".r.findAllIn(s)
      .filter(_.head.isDigit).map(plain).toSet

  private def plain(n: String) = BigDecimal(n).bigDecimal.stripTrailingZeros.toPlainString

  /** the numbers a message states, in the ways a task may write them again: "12,000" as 12000, "6%" as 0.06 */
  private[abilities] def stated(message: String): Set[String] =
    numbers(message) ++ numbers(weft.graph.loop.Plain.figures(message)) ++
      numbers("\\d{1,3}(?:,\\d{3})+".r.replaceAllIn(message, _.matched.replace(",", ""))) ++
      "(\\d+(?:\\.\\d+)?)\\s*[×x*·]\\s*10\\s*\\^\\s*([+-]?\\d{1,3})".r.findAllMatchIn(message)
        .map(m => plain(s"${m.group(1)}e${m.group(2)}")) ++
      "(\\d+(?:\\.\\d+)?)\\s*%".r.findAllMatchIn(message).map(m => plain((BigDecimal(m.group(1)) / 100).toString)) ++
      Set("0", "1", "2")
