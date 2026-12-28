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
  private lazy val others: List[List[(String, Formula)]] = task.others.map(said)
  /** those that say something else, and not only less */
  private lazy val otherwise = task.others.filterNot(omits).map(said)
  private def said(gs: List[Given]): List[(String, Formula)] =
    val fs = gs.flatMap(g => st.read(g.says).toOption.toList.flatMap(Statement.parts).map(f => show(f) -> f))
    val speaks = fs.flatMap(_._2.free).toSet
    // a name this reading has no use for ("s, their sum") is no doubt of what it was made to stand for
    val names = conditions.map(_._2).flatMap(Statement.parts).collect {
      case f @ Eq(v: V, t) if !speaks(v) && !t.free(v) => v -> f
      case f @ Eq(t, v: V) if !speaks(v) && !t.free(v) => v -> f
    }.distinctBy(_._1).map(_._2)
    fs ++ names.map(f => show(f) -> f)

  /** AN OUTVOTED READING THAT ONLY LEFT SOMETHING OUT ("a = 1 -> ..." and not what holds where a = 0; "everyone speaks
   * one of them" not said) is no doubt of what the others say: all it says, they say too. What it lacks must be words
   * of the text: a condition that quotes none may be made up by those who have it. `p <= 0.5` where they have `p = 0`
   * left nothing out, it understood the words otherwise: a bound counts only where they have it, as strict. One that
   * says nothing of what is asked left out the very thing the answer hangs on: that is a doubt. Not
   * asked where they contradict themselves: all follows from that */
  private def omits(other: List[Given]): Boolean =
    val read = other.map(g => st.read(g.says))
    val says = read.flatMap(_.toOption).flatMap(Statement.parts)
    val (own, equal) = conditions.map(_._2).flatMap(Statement.parts).partition(order)
    val known = (own ++ equal ++ definitions).map(judge.assume)
    val theirs = (says ++ definitions).map(judge.assume)
    def by(f: Formula, g: Formula) = follows(f, (g :: equal ++ definitions).map(judge.assume)).isDefined
    def as(f: Formula) = !order(f) || sign(f) || own.exists(g => by(f, g) && by(g, f))
    def lost(f: Formula) = !sign(f) && follows(f, theirs).isEmpty
    val wanted = asked.toOption.toList.flatMap {
      case Goal.Values(vs) => vs
      case Goal.Statement(f, _) => f.free
      case Goal.Bound(t, _) => t.free
    }
    def told(v: V) = says.exists(f => f.free.contains(v) && !sign(f))
    read.forall(_.isRight) && wanted.forall(told) && says.forall(f => follows(f, known).isDefined && as(f)) &&
      conditions.forall((quote, f) => Reading.quotes(task.text, quote) || !Statement.parts(f).exists(lost))
  private def order(f: Formula): Boolean = f match
    case Le(_, _) | Lt(_, _) => true
    case _ => false
  /** `x >= 0`, `x > 0`: what a count is, whoever says it */
  private def sign(f: Formula): Boolean = f match
    case Le(n, _: V) => look.value(n, Map.empty).contains(Rat.zero)
    case Lt(n, _: V) => look.value(n, Map.empty).contains(Rat.zero)
    case _ => false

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
      case Outcome.Contradictory(_, t) =>
        hangs(end, Some(t), others).orElse(question).orElse(freely().map(Doubt.Freely(_)))
      case _ => None
    doubt.fold(end.outcome)(Outcome.Open(_, end.outcome))

  private def question: Option[Doubt] =
    task.asks.headOption.map(a => Doubt.Read(s"the question: ${Reading.ask(a)}", None))

  private def hangs(end: End, proof: Option[Thm],
      from: => List[List[(String, Formula)]] = otherwise): Option[Doubt] =
    from.iterator.flatMap { other =>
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
