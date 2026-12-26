package weft.steps

import okay.proof.Formula
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.V

/** AN END AGAINST THE OTHER READINGS of the text: given as the answer only if it holds in each of them */
private[steps] final class Settled(posed: Posed):
  import Posed.*
  import posed.*

  /** the other readings made of the text, by those who differed */
  private lazy val others: List[List[(String, Formula)]] =
    task.others.map { gs =>
      val fs = gs.flatMap(g => st.read(g.says).toOption.toList.flatMap(Statement.parts).map(f => show(f) -> f))
      val speaks = fs.flatMap(_._2.free).toSet
      // a name this reading has no use for ("s, their sum") is no doubt of what it was made to stand for
      val names = conditions.map(_._2).flatMap(Statement.parts).collect {
        case f @ Eq(v: V, t) if !speaks(v) && !t.free(v) => v -> f
        case f @ Eq(t, v: V) if !speaks(v) && !t.free(v) => v -> f
      }.distinctBy(_._1).map(_._2)
      fs ++ names.map(f => show(f) -> f)
    }

  /** THE END HOLDS HOWEVER THE TEXT WAS READ: every condition the proof uses follows from each of the other readings,
   * and what was shown possible (each value answered) is possible under it too, by an example of its own. Judged by
   * meaning: the same condition is written in many ways */
  def apply(end: End): Outcome =
    def hangs(proof: Option[Thm]): Option[String] =
      others.iterator.flatMap { other =>
        val fs = other.map(_._2) ++ definitions
        val known = fs.map(judge.assume)
        val used = conditions.map(_._2).filter(f => proof.exists(_.hyps.contains(f))).flatMap(Statement.parts)
        def possible(f: Formula) =
          examples(f :: fs).nonEmpty || end.roots && engines.find(Question.Roots(fs)).nonEmpty
        used.find(f => follows(f, known).isEmpty).map(show).orElse(
          if end.shown.forall(possible) then None
          // the condition of the other reading that this one does not make: it is what the answer hangs on
          else other.find((_, f) => follows(f, conditions.map(c => judge.assume(c._2))).isEmpty)
            .orElse(other.headOption).map(_._1))
      }.nextOption()
    (end.outcome match
      case Outcome.Solved(_, _, _, t) => hangs(Some(t))
      case Outcome.Yes(t) => hangs(Some(t))
      case Outcome.Impossible(_, t) => hangs(Some(t))
      case Outcome.No(_) => hangs(None)
      case _ => None
    ).orElse(task.asks.headOption.map(a => s"the question: ${Reading.ask(a)}").filter(_ => ended(end.outcome)))
      .fold(end.outcome)(Outcome.Unsettled(_, end.outcome))

  private def ended(o: Outcome): Boolean = o match
    case Outcome.GaveUp(_) | Outcome.Unsettled(_, _) | Outcome.Disputed(_, _) => false
    case _ => true
