package weft.abilities

import okay.effects.json.Json

/** WHAT IS ASKED: the words, and the facts they are about when they come as data (`["parent", "Olga", "Anna"]`) */
final case class Task(text: String, facts: Vector[Vector[String]] = Vector.empty)

/** how far an answer can be trusted, the weakest first */
enum Sure(val say: String):
  /** a relation somebody taught whose examples no person has confirmed */
  case Provisional extends Sure("by a taught rule that no person has confirmed yet: say so")
  /** the engine is exact, the reading of the words was not measured */
  case Read extends Sure("exact for UNDERSTOOD: if that is not what was asked, do not use it")
  /** the engine is exact and the reading was checked: against the words, or by a calibrated bar */
  case Checked extends Sure("exact")

  /** the same of values computed on the way to an answer */
  def partly: String = this match
    case Checked => "these values are exact: use them, do not compute them again. Nothing else here was computed"
    case _ => "exact for what is written above: check that it is what the message means. Nothing else was computed"

/** THE ANSWERS THERE ARE. Never a guess */
enum Reply:
  case Answered(understood: String, because: Vector[String], answer: String, sure: Sure)
  /** not the answer but what was computed on the way to it: `how`, and the values. The model goes on from them */
  case Partly(how: String, found: Vector[String], sure: Sure)
  case Unsure(maybe: Vector[String])
  case Cannot(why: String)

  /** the words a model or a person reads: the same lines whatever ability answered, the answer the last of them (who
   * reads one line reads the last) */
  def text: String = this match
    case Answered(understood, because, answer, sure) =>
      (Option.when(understood.nonEmpty)(s"UNDERSTOOD: $understood") ++ because ++
        Vector(s"SURE: ${sure.say}", s"ANSWER: $answer")).mkString("\n")
    case Partly(how, found, sure) =>
      (s"COMPUTED: $how" +: found :+ s"SURE: ${sure.partly}").mkString("\n")
    case Unsure(maybe) => s"UNSURE: it may mean ${maybe.mkString(" or ")}. Ask which, or say it in other words."
    case Cannot(why) => s"CANNOT: $why\nNothing was computed. An answer of your own is a guess: say that it is one."

/** AN ABILITY (specs/abilities.md §2): something a model can have done exactly. The model's part is only the MEANING;
 * the engine behind `solve` knows no model */
trait Ability:
  def name: String
  /** what it answers, one line */
  def about: String
  /** whether the task's data is of the kind it takes. Decided by the data, no model asked */
  def takes(task: Task): Boolean
  def solve(task: Task): Reply

/** A TOOL as a model or an MCP client is told of it, and its answer */
final case class Tool(name: String, description: String, schema: Json, call: Json => String)
