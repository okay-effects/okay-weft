package weft.steps

import okay.proof.{Formula, Linear, Sort, Term}
import okay.proof.Formula.*
import okay.proof.Kernel.Thm
import okay.proof.Term.V

/** AN ANSWER JUDGED: is it one to what is asked; and, once proved to be all there is, is each value it gives
 * possible */
private[steps] final class Answers(posed: Posed):
  import Posed.*
  import posed.*

  /** what the text says as an answer, or why it is none */
  def read(text: String): Either[String, Formula] = asked.flatMap {
    case Goal.Statement(g, _) => Right(g)
    case g: Goal.Bound => bound(g, text)
    case Goal.Values(vs) => st.read(text).map(computed).filterOrElse(
        f => Statement.options(f).forall(gives(vs, _)),
        s"an answer gives a number for each of ${vs.map(_.name).mkString(", ")} (several answers: joined by 'or')"
      )
  }

  /** `t`, an answer `read` and proved: the end, if it is possible too */
  def shown(t: Thm): Either[Verdict, End] =
    def solved(es: List[Map[V, Rat]], of: List[Formula]) =
      Right(End(Outcome.Determined(Answer.Values(show(t.concl), es.map(show), rests(t), t)), of))
    asked match
      case Left(why) => Left(Verdict.Unfit(why))
      case Right(_: Goal.Statement) => Right(End(Outcome.Determined(Answer.Yes(t))))
      case Right(_: Goal.Bound) =>
        val reached = t.concl match { case Le(a, b) => Eq(a, b); case g => g }
        examples(given_(reached)) match
          case m :: _ => solved(List(m), List(reached))
          case Nil => Left(Verdict.Open("the bound is proved, but no example reaches it: is there a better one?"))
      case Right(_: Goal.Values) =>
        val options = Statement.options(t.concl)
        val es = options.map(o => o -> examples(given_(o)).headOption)
        val real = if integers.isEmpty && es.exists(_._2.isEmpty) then reals(options) else None
        def impossible(o: Formula) = follows(False, given_(o).map(judge.assume)).isDefined
        if real.nonEmpty then
          Right(End(Outcome.Determined(Answer.Values(show(t.concl), real.get, rests(t), t)), options, roots = true))
        else
          es.collect { case (o, None) => o } match
            case out if out.nonEmpty && out.forall(impossible) => Left(Verdict.Unfit(
                "nothing else is possible, but these are not possible either: " +
                  s"${out.map(show).mkString("; ")}. Leave them out and answer the rest"))
            case o :: _ => Left(Verdict.Open(
                s"nothing else is possible, but no example with ${show(o)} was found that satisfies every condition: " +
                  "say every unknown's value there (claim them), or show that case impossible"))
            case Nil => solved(es.flatMap(_._2), options)

  /** the number itself: `x = 3`, where `x + 1 = 4` is a condition as good, and no answer to stop at; or, there being no
   * other word for a fraction, what `x = 180/7` is read as */
  def valued(vs: List[V], o: Formula): Boolean = vs.forall(v =>
    Statement.parts(o).exists {
      case e @ Eq(a, b) => Set(a, b)(v) && Set(a, b).exists(_.free.isEmpty) || fraction(v, e)
      case _ => false
    })
  private def fraction(v: V, e: Eq): Boolean = v.sort == Sort.Dec && e.free == Set(v) &&
    (Linear.comparison(e).map(_._1) match
      case Some(l) => l.coeffs.toList match
          case List((`v`, c)) =>
            val n = Rat.zero - Rat.of(BigDecimal(l.const)) / Rat.of(BigDecimal(c))
            !n.whole && st.read(s"${v.name} = $n").contains(e)
          case _ => false
      case None => false)

  /** a number for each of what is asked */
  def gives(vs: List[V], o: Formula): Boolean = vs.forall(v =>
    Statement.parts(o).exists {
      case Eq(a, b) => Set(a, b).exists(_ == v) && Set(a, b).exists(_.free.isEmpty) || (a.free ++ b.free) == Set(v)
      case _ => false
    }
  )

  /** the values worked out: `x = 3*(5 + 1)` is `x = 18` */
  private def computed(f: Formula): Formula = f match
    case Or(a, b) => Or(computed(a), computed(b))
    case And(a, b) => And(computed(a), computed(b))
    case Eq(a, b) =>
      def value(v: Term, t: Term) = v match
        case x: V if t.free.isEmpty =>
          look.value(t, Map.empty).flatMap(n => st.read(s"${x.name} = $n").toOption)
        case _ => None
      value(a, b).orElse(value(b, a)).getOrElse(f)
    case _ => f

  /** each option shown possible by real numbers no fraction is: a solution of the conditions, which is one of the
   * options (that is proved) and cannot be another */
  private def reals(options: List[Formula]): Option[List[String]] =
    val found = engines.find(Question.Roots(given_())).getOrElse(Nil)
    val whose = found.flatMap(m =>
      options.filter(Real.truth(_, m) != Some(false)) match
        case List(o) => Some(o -> m)
        case _ => None)
    Option.when(options.forall(o => whose.exists(_._1 == o)))(options.map { o =>
      val m = whose.find(_._1 == o).get._2
      val said = Statement.parts(o).collect { case Eq(v: V, _) => v }
      (Statement.parts(o).map(show) ++ st.variables.filterNot(said.contains).map(v => s"${v.name} ≈ ${m(v).about}"))
        .mkString(", ")
    })
