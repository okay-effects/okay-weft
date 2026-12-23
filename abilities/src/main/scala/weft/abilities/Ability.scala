package weft.abilities

import okay.effects.json.Json

/** WHAT IS ASKED: the words, and the facts they are about when they come as data (`["parent", "Olga", "Anna"]`) */
final case class Task(text: String, facts: Vector[Vector[String]] = Vector.empty)

/** how far an answer can be trusted, the weakest first */
enum Sure(val say: String):
  /** a relation somebody taught whose examples no person has confirmed */
  case Provisional extends Sure("by a taught rule nobody has confirmed yet: say so")
  /** no engine: a model worked it out and a model checked it */
  case Judged extends Sure("NOT exact: worked out and checked by a model, no solver took it")
  /** the engine is exact, the reading of the words was not measured */
  case Read extends Sure("exact for UNDERSTOOD: if that is not what was asked, do not use it")
  /** the engine is exact and the reading was checked: against the words, or by a calibrated bar */
  case Checked extends Sure("exact")

/** THE THREE ANSWERS THERE ARE. Never a guess */
enum Reply:
  case Answered(understood: String, because: Vector[String], answer: String, sure: Sure)
  case Unsure(maybe: Vector[String])
  case Cannot(why: String)

  /** the words a model or a person reads: the same lines whatever ability answered, the answer the last of them (who
   * reads one line reads the last) */
  def text: String = this match
    case Answered(understood, because, answer, sure) =>
      (Option.when(understood.nonEmpty)(s"UNDERSTOOD: $understood") ++ because ++
        Vector(s"SURE: ${sure.say}", s"ANSWER: $answer")).mkString("\n")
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
