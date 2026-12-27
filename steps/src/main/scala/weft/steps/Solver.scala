package weft.steps

import okay.proof.Certificate

/** A TASK FROM ITS TEXT TO THE WORDS OF ITS END, whoever the model is: `Main` asks it over HTTP, the gateway that serves
 * it asks in its own process */
object Solver:
  /** THE MODEL ALONE, free to reason, no form asked of it (held to a grammar it wrote no reasoning and an empty
   * answer): what is given, marked as not proved, where there is no proof */
  val aloneWords: String =
    "Solve the task. Think step by step and check your result. End with one line \"ANSWERS: \" and a JSON list of " +
      "every possible answer, each the list of the numbers asked, in the order asked: ANSWERS: [[1, 2], [3, 4]]. " +
      "No answer is possible: ANSWERS: []"

  /** the line it ends with, as it wrote it */
  def answers(reply: String): Option[String] =
    raw"ANSWERS:[\s*]*(\[.*\])".r.findAllMatchIn(reply).toList.lastOption.map(_.group(1))

  /** the run came to an end that is proved */
  def proved(r: Either[String, Run]): Boolean = r.exists(_.outcome match
    case Outcome.Determined(_) | Outcome.Contradictory(_, _) => true
    case _ => false)

  /** the answer in a reply of the model alone; None where it says that none is possible */
  def freely(reply: String): Option[String] =
    Some(answers(reply).getOrElse("no answer it could state")).filter(_.filterNot(_.isWhitespace) != "[]")

  /** `alone`: the reply of the model solving freely, asked for only where the conditions contradict each other */
  def solve(task: Task, model: Model, budget: Int, out: String => Unit, alone: => String): Either[String, Run] =
    Steps.of(task).map(_.solve(
      model.propose(model.draft(task)),
      budget,
      t =>
        out(s"  ${Model.say(t.move)}    (${t.why})\n      ${Model.say(t.verdict)}"),
      plain = true,
      freely = () => freely(alone)
    ))

  def told(r: Run): String = r.outcome match
    case Outcome.Determined(Answer.Values(a, es, rests, p)) =>
      val again = Certificate.checkAlone(Certificate.of(p)).fold(
        w => s"THE CERTIFICATE DOES NOT CHECK: $w",
        _ => "the proof checked again from its text"
      )
      val near =
        if es.exists(_.contains("≈")) then " (≈: there is such a number, by a change of sign; not the kernel's proof)"
        else ""
      s"SOLVED: $a\n  nothing else is possible: proved from\n" +
        s"${rests.map("    " + _).mkString("\n")}\n  possible: ${es.mkString("; ")}$near\n  $again"
    case Outcome.Determined(Answer.Yes(_)) => "PROVED"
    case Outcome.Determined(Answer.No(e)) => s"NO: $e fits every condition"
    case Outcome.Contradictory(rests, _) =>
      s"THE CONDITIONS CONTRADICT EACH OTHER:\n${rests.map("    " + _).mkString("\n")}"
    case Outcome.Open(Doubt.Read(c, other), end) =>
      s"NOT SETTLED: the text may or may not say \"$c\", and the answer hangs on it. " +
        other.fold("")(e => s"Read otherwise, this is possible: $e. ") + "Read as it was:\n" +
        told(Run(end, r.turns))
    case Outcome.Open(Doubt.Freely(other), end) =>
      s"NOT SETTLED: as the text was read, no answer is possible; solved freely, the model finds $other. " +
        s"One of these conditions may be read wrongly:\n${told(Run(end, r.turns))}"
    case Outcome.Unknown(known) => s"NOT SOLVED. Known so far:\n${known.map("    " + _).mkString("\n")}"
