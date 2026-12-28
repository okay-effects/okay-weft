package weft.steps

import okay.proof.Formula
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.V

/** WHAT THE ENGINES SEE OF A TASK BEFORE ANY STEP, AND ON THE WAY: the values that fit, the best one met. They direct
 * the proposer and prove nothing, but for `whole` */
private[steps] final class Observed(posed: Posed):
  import Posed.*
  import posed.*

  /** WHAT FITS, FIRST, then the proof that nothing else does: the values of what is asked in examples of the
   * each search with those met left out. None where they are many. An observation: there may be others */
  lazy val found: List[String] = asked match
    case Right(Goal.Values(vs)) =>
      def also(met: List[Formula]): List[Formula] =
        if met.length > 8 then Nil
        else
          examples(given_(met.map(Statement.not)*)).headOption match
            // 180/7 is said as 7*a = 180. Of any amounts there are values without end: one more is looked for, not
            // eight
            case Some(m) if vs.forall(m(_).whole) || met.length < 2 =>
              also(met :+ vs.map(v =>
                if m(v).whole then Eq(v, literal(v, m(v).n)): Formula
                else st.read(s"${v.name} = ${m(v)}").fold(sys.error, identity)).reduceRight(And(_, _)))
            case Some(_) => Nil
            case None => met
      whole.map(t => Statement.options(t.concl)).fold(also(Nil))(os => if os.length > 8 then Nil else os).map(show)
    case _ => Nil

  /** EVERY ANSWER AND THAT THERE IS NO OTHER, at once, where the tree of cases can be gone through whole */
  lazy val whole: Option[Thm] = asked match
    case Right(Goal.Values(vs)) =>
      engines.find(Question.Every(vs, given_().map(judge.assume))).filter(_.concl != False)
    case _ => None

  /** the best there is, as far as is seen, where the largest or smallest is asked: what it comes to, and where */
  def best: Option[(Rat, String)] = asked.toOption.collect { case g: Goal.Bound => g }.flatMap(best(_, None))
  private def best(g: Goal.Bound, from: Option[Map[V, Rat]]): Option[(Rat, String)] =
    engines.find(Question.Best(g.e, g.most, given_(), from)).flatMap(valued(g, _))
  private def valued(g: Goal.Bound, m: Map[V, Rat]): Option[(Rat, String)] = look.value(g.e, m).map(_ -> seen(m))

  /** the best value met where the largest or smallest is asked: of examples that fit every condition */
  def better(old: Option[(Rat, String)], move: Move): Option[(Rat, String)] = asked match
    case Right(g @ Goal.Bound(e, most)) =>
      val fs = move match
        case Move.Try(t) => st.read(tried(t)).toOption.toList
        case Move.Claim(t) => st.read(t).toOption.map(Statement.not).toList
        case Move.Answer(t) => bound(g, t).toOption.map(Statement.not).toList
        case _ => Nil
      fs.flatMap(f => examples(given_(f))).find(m =>
        look.value(e, m).exists(n => old.forall((o, _) => n != o && (n.compare(o) > 0) == most))
      ).flatMap(m => best(g, Some(m))).orElse(old)
    case _ => None

  /** a try proves nothing: remarks after the statement are let be */
  def tried(t: String): String =
    if st.read(t).isRight then t else t.split(raw"\.\s| satisf| gives").head
