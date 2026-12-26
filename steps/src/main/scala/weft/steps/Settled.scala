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

  /** THE END HOLDS HOWEVER THE TEXT WAS READ: it follows from each of the other readings, itself or by every condition
   * its proof uses, and what was shown possible (each value answered) is possible under it too, by an example of its
   * own. Judged by meaning: the same condition is written in many ways, and names on the way to the answer (Cleo's
   * marbles after the third giving) are given otherwise.
   *
   * NO ANSWER IS POSSIBLE, as the text was read: proved, and yet a slip of the reading ends so too. `freely`: what is
   * found by another route, that has no reading to share the slip with; None: no answer either */
  def apply(end: End, freely: () => Option[String]): Outcome =
    val doubt = end.outcome match
      case Outcome.Determined(Answer.Values(_, _, _, t)) => hangs(end, Some(t)).orElse(question)
      case Outcome.Determined(Answer.Yes(t)) => hangs(end, Some(t)).orElse(question)
      case Outcome.Determined(Answer.No(_)) => hangs(end, None).orElse(question)
      case Outcome.Contradictory(_, t) => hangs(end, Some(t)).orElse(question).orElse(freely().map(Doubt.Freely(_)))
      case _ => None
    doubt.fold(end.outcome)(Outcome.Open(_, end.outcome))

  private def question: Option[Doubt] =
    task.asks.headOption.map(a => Doubt.Read(s"the question: ${Reading.ask(a)}", None))

  private def hangs(end: End, proof: Option[Thm]): Option[Doubt] =
    others.iterator.flatMap { other =>
      val fs = other.map(_._2) ++ definitions
      val known = fs.map(judge.assume)
      val used = conditions.map(_._2).filter(f => proof.exists(_.hyps.contains(f))).flatMap(Statement.parts)
      def possible(f: Formula) =
        examples(f :: fs).nonEmpty || end.roots && engines.find(Question.Roots(fs)).nonEmpty
      def loose = used.find(f => follows(f, known).isEmpty).map(show)
      (if proof.exists(t => follows(t.concl, known).isDefined) then None else loose).orElse(
        if end.shown.forall(possible) then None
        // the condition of the other reading that this one does not make: it is what the answer hangs on
        else other.find((_, f) => follows(f, conditions.map(c => judge.assume(c._2))).isEmpty)
          .orElse(other.headOption).map(_._1)
      ).map(says =>
        Doubt.Read(says, proof.flatMap(t => examples(Statement.not(t.concl) :: fs).headOption).map(show)))
    }.nextOption()
