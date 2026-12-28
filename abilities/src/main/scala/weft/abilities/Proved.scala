package weft.abilities

import weft.steps.{Answer, Ask as Asks, Engines, Model, Move, Outcome, Reading, Steps}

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
        // "s = 2000" to "how much money?" was cents, said only among the words understood
        def meant(answer: String) =
          t.unknowns.filter(u => u.meaning.trim.nonEmpty && s"\\b${u.name}\\b".r.findFirstIn(answer).isDefined) match
            case Nil => ""
            // the reader writes of a Russian task in English as often as not: then the task's own question
            case us if us.exists(u => Proved.cyrillic(u.meaning) != Proved.cyrillic(task.text)) =>
              s" (${Reading.sentences(task.text).last})"
            case List(u) => s" (${u.meaning.trim})"
            case us => us.map(u => s"${u.name}: ${u.meaning.trim}").mkString(" (", ", ", ")")
        def told(answer: String, because: Vector[String]) =
          Reply.Answered(understood, because :+ "proved from these conditions", answer, Sure.Read)
        steps.solve(_ => (Move.Drop, ""), 1, plain = true).outcome match
          case Outcome.Determined(Answer.Values(says, examples, rests, _)) =>
            t.ask match
              case Asks.Max(_) | Asks.Min(_) =>
                told(Proved.valued(says) + meant(Proved.valued(says)),
                  rests.toVector ++ examples.map(e => s"reached at $e") :+ "nothing better is possible")
              case Asks.Find(names) =>
                val values = Proved.found(names, examples).getOrElse(says)
                told(values + meant(values), rests.toVector :+ "nothing else is possible")
              case _ => told(says, rests.toVector :+ "nothing else is possible")
          case Outcome.Determined(Answer.Yes(_)) => told("yes", Vector.empty)
          case Outcome.Determined(Answer.No(example)) => told("no", Vector(s"it is not so for $example"))
          // a slip of the reading ends so too, so it is not told as the answer
          case Outcome.Contradictory(rests, _) =>
            Reply.Cannot(s"as it was read, the conditions contradict each other: ${rests.mkString("; ")}")
          case Outcome.Open(_, _) => Reply.Cannot("two readings of the words give different answers")
          case Outcome.Unknown(_) => Reply.Cannot("neither proved nor refuted")

object Proved:
  private def cyrillic(s: String): Boolean = s.exists(c => c >= 'а' && c <= 'ґ')

  /** a bound that is reached, as a value: `e <= 82` is `e = 82`, `52 <= n` is `n = 52` */
  private def valued(bound: String): String = bound.split(" <= ") match
    case Array(n, e) if n.forall(c => c.isDigit || c == '-') => s"$e = $n"
    case Array(e, n) => s"$e = $n"
    case _ => bound

  /** what is asked, a value each: `d = 350/9`, proved as `9*d = 350`. None: a value no fraction is */
  private def found(names: List[String], examples: List[String]): Option[String] =
    val all = examples.map { e =>
      val at = e.split(", ").map(_.split(" = ")).collect { case Array(n, v) => n -> v }.toMap
      names.map(n => at.get(n).map(v => s"$n = $v"))
    }
    Option.when(all.nonEmpty && all.forall(_.forall(_.nonEmpty)))(
      all.map(_.flatten.mkString(" and ")).distinct.mkString(" or "))

  /** the system's words, the user's, the type of the reply, the temperature => the reply */
  type Ask = (String, String, weft.graph.loop.Ty, Double) => String
