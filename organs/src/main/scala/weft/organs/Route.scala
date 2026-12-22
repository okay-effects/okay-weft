package weft.organs

import okay.frames.Hole
import okay.scala3.*

/** AN ORGAN READY TO BE ASKED, its data and bar with it. The term and answer types are its own, held as members, so
 * organs of different types stand in one list without casts */
sealed trait Attached:
  type Data
  type Term
  type Answer
  def name: String
  def read[R[_]](text: String, language: String)(using In[Weigh, R]): Reply[Data, Term, Answer] ! R

object Attached:
  private final case class Of[D, T, A](o: Installed[D, T, A], data: D, bar: Bar) extends Attached:
    type Data = D
    type Term = T
    type Answer = A
    def name: String = o.organ.name
    def read[R[_]](text: String, language: String)(using In[Weigh, R]): Reply[D, T, A] ! R =
      Read[D, T, A, R](o, data, text, bar, language)

  def apply[D, T, A](o: Installed[D, T, A], data: D,
      bar: Bar): Attached { type Data = D; type Term = T; type Answer = A } =
    Of(o, data, bar)

/** ROUTING IS A READING (specs/organs.md §5): which organ answers is one choice among the organs and `none`, weighed
 * by the same effect and held to its own bar */
object Route:
  val none = "none"

  enum Routed:
    case To(organ: Attached)
    case Nobody
    case Unsure(between: Vector[String])

  def apply[R[_]](organs: Vector[Attached], text: String, bar: Bar)(using In[Weigh, R]): Routed ! R =
    val hole = Hole("organ", organs.map(_.name) :+ none)
    if organs.isEmpty then pure(Routed.Nobody)
    else
      Weigh.scores[R](text, Vector.empty, hole).map { scores =>
        if scores.size != hole.options.size then Routed.Unsure(Vector.empty)
        else
          val ranked = scores.indices.sortBy(-scores(_)).toVector
          if scores(ranked(0)) - scores(ranked(1)) < bar.margin then
            Routed.Unsure(Vector(hole.options(ranked(0)), hole.options(ranked(1))))
          else if ranked(0) == organs.size then Routed.Nobody
          else Routed.To(organs(ranked(0)))
      }
