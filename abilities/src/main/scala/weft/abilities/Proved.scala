package weft.abilities

import weft.steps.{Answer, Engines, Model, Move, Outcome, Reading, Steps}

/** A TASK OF CONDITIONS, ITS ANSWER PROVED (specs/steps.md): read twice by the model into conditions on unknowns, and
 * what follows from them, and that nothing else is possible, proved by okay-proof's kernel. `ask`: the model. The
 * model proposes no step here: every answer proved so far was found by the search, and its steps cost minutes.
 * `stop`: throws once nobody waits for the answer, asked all through the search. */
final class Proved(ask: Proved.Ask, stop: () => Unit = () => ()) extends Ability:
  def name = Calculator.conditions.name
  def about = Calculator.conditions.about
  def takes(task: Task) = task.facts.isEmpty
  def solve(task: Task): Reply = Engines.stopping(stop)(answered(task))
  private def answered(task: Task): Reply =
    Model(ask).read(task.text).flatMap(t => Steps.of(t).map(t -> _)) match
      case Left(why) => Reply.Cannot(why.linesIterator.nextOption().getOrElse("it could not be read"))
      case Right((t, steps)) =>
        val understood = (t.givens.map(_.says) :+ Reading.ask(t.ask)).mkString("; ") + ", where " +
          t.unknowns.map(u => s"${u.name}: ${u.meaning}").mkString(", ")
        def told(answer: String, because: Vector[String]) =
          Reply.Answered(understood, because :+ "proved from these conditions", answer, Sure.Read)
        steps.solve(_ => (Move.Drop, ""), 1, plain = true).outcome match
          case Outcome.Determined(Answer.Values(says, _, rests, _)) =>
            told(says, rests.toVector :+ "nothing else is possible")
          case Outcome.Determined(Answer.Yes(_)) => told("yes", Vector.empty)
          case Outcome.Determined(Answer.No(example)) => told("no", Vector(s"it is not so for $example"))
          // a slip of the reading ends so too, so it is not told as the answer
          case Outcome.Contradictory(rests, _) =>
            Reply.Cannot(s"as it was read, the conditions contradict each other: ${rests.mkString("; ")}")
          case Outcome.Open(_, _) => Reply.Cannot("two readings of the words give different answers")
          case Outcome.Unknown(_) => Reply.Cannot("neither proved nor refuted")

object Proved:
  /** the system's words, the user's, the type of the reply, the temperature => the reply */
  type Ask = (String, String, weft.graph.loop.Ty, Double) => String
