package weft.organs

import okay.frames.*

/**
 * AN ORGAN (specs/organs.md §3, §11): a model extended by an exact solver. The CORE is the space of meanings and the
 * engine that answers them; it does not know the model. The model's part (the socket) is the `Weigh` effect alone.
 *
 * `reference` defines what a meaning's answer is. A fast handler serves instead of it, and may do so only after
 * `install` has found the two equal on every case.
 */
final case class Organ[D, T, A](name: String, version: String, space: Space[D, T],
    reference: (D, T) => Either[String, A], fast: Option[(D, T) => Either[String, A]] = None)

/** a case of an organ's domain, written by hand or by an oracle: over `data`, the text means `term`, whose answer is
 * `answer` */
final case class Case[D, T, A](data: D, text: String, term: T, answer: A)

/** a law an organ breaks, on which case */
final case class Broken(law: String, text: String, why: String):
  override def toString: String = s"$law on «$text»: $why"

/** AN ORGAN WHOSE LAWS HELD: made by `install` alone, the only thing a reading takes */
final class Installed[D, T, A] private (val organ: Organ[D, T, A]):
  def answer(data: D, term: T): Either[String, A] = organ.fast.getOrElse(organ.reference)(data, term)

object Installed:
  /** every law on every case; with no case there is nothing to trust, so it is refused:
   *  - `reach`: the meant term is offered step by step and the choices close to it;
   *  - `roundTrip`: the term said in each language parses back to it;
   *  - `distinct`: no two meant terms are said the same way;
   *  - `reference`: the reference answers the case's answer;
   *  - `fast`: the fast handler answers what the reference answers, refusals included */
  def install[D, T, A](organ: Organ[D, T, A], cases: Seq[Case[D, T, A]],
      languages: Seq[String]): Either[Vector[Broken], Installed[D, T, A]] =
    val none = Option.when(cases.isEmpty)(Broken("cases", "", "no case: nothing was checked")).toVector
    val each = cases.toVector.flatMap { c =>
      val said = languages.toVector.flatMap(l =>
        Laws.roundTrip(organ.space)(c.data, c.term, Seq(l)).map(Broken("roundTrip", c.text, _)))
      val reach = Laws.reach(organ.space)(c.data, c.text, c.term).map(Broken("reach", c.text, _))
      val ref = organ.reference(c.data, c.term)
      val exact = Option.when(ref != Right(c.answer))(Broken("reference", c.text, s"$ref, not ${c.answer}"))
      val quick = organ.fast.flatMap { f =>
        val got = f(c.data, c.term)
        Option.when(got != ref)(Broken("fast", c.text, s"$got, the reference $ref"))
      }
      reach.toVector ++ said ++ exact ++ quick
    }
    val distinct = cases.groupBy(_.data).toVector.flatMap { (data, cs) =>
      languages.flatMap(l =>
        Laws.distinct(organ.space)(data, cs.map(_.term), l).map(Broken("distinct", cs.head.text, _)))
    }
    val broken = none ++ each ++ distinct
    if broken.isEmpty then Right(new Installed(organ)) else Left(broken)
