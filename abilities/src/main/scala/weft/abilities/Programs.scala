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
      "with every condition on it (a limit, an exception, a unit). Print each value with its name and unit: " +
      "print(\"total wait, s:\", total). At most eight prints. No input, no files, no imports but math, itertools " +
      "and datetime. Answer with the program in one ```python block and nothing else. If the message gives nothing to " +
      "compute from, answer only: NONE"

  /** a program written for a message and run; one that fails is written once more, told why */
  def written(text: String, write: (Vector[Json], Int) => String): Option[Reply.Partly] =
    def message(role: String, content: String) = Json.obj("role" -> Json.Str(role), "content" -> Json.Str(content))
    def attempt(n: Int, before: Vector[Json]): Option[Reply.Partly] =
      val said = write(message("system", asking) +: message("user", text) +: before, n)
      fenced(said + "\n```", Set("", "python", "py", "python3")).headOption.flatMap { source =>
        run(source).filterOrElse(_.printed.nonEmpty, "it prints nothing") match
          case Right(t) =>
            val (known, made) = (numbers(source) -- stated(text) -- factors).toVector.sorted
              .partition(constants.contains)
            Some(Reply.Partly("a program written for this message was run exactly:\n" + source.trim,
              s"PRINTED: ${cut(t.printed, 2000)}" +: (known.map(c => s"Taken as known: ${constants(c)}") ++
                Option.when(made.nonEmpty)(
                  s"The program has numbers the message does not state: ${made.mkString(", ")}")),
              Sure.Read))
          case Left(why) if n < 2 =>
            attempt(n + 1, Vector(message("assistant", said), message("user", s"It failed: $why. Write it again.")))
          case _ => None
      }
    attempt(1, Vector.empty)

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
