package weft.organs.model

import okay.frames.Hole
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.models.Lm
import weft.organs.Weigh

/** A MODEL SMALL ENOUGH TO COUNT BY HAND: after token t the next token is t+1 (mod 4) with logit `strength`, the
 * others 0. Its state is the tokens fed */
final class Successor(strength: Float) extends Lm:
  type State = Vector[Int]
  def fresh[R[_]](capacity: Int, extra: List[T])(using In[Tensor, R], In[Throws % ShapeError, R]): State ! R =
    pure(Vector.empty)
  def step[R[_]](ids: T, st: State, extra: List[T])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, State) ! R =
    Tensor.readInts[R](ids).flatMap { fed =>
      val last = fed.last
      Tensor.const[R](Shape(1, 1, 4), Vector.tabulate(4)(v => if v == (last + 1) % 4 then strength else 0f)*)
        .map(_ -> (st ++ fed))
    }
  def stepMany[R[_]](tokens: Vector[Int], sts: Vector[State])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[State]) ! R =
    Throws.raise[ShapeError, R](ShapeError("one at a time"))
  def keep(st: State) = Nil
  def length(st: State) = st.size
  def cut(st: State, len: Int) = Option.when(len <= st.size)(st.take(len))

class ModelWeighSuite extends munit.FunSuite:
  type App[X] = (Weigh + Tensor + Throws % ShapeError)[X]
  type Below[X] = (Tensor + Throws % ShapeError)[X]
  private val lm = Successor(2f)
  private val hit = 2.0 - math.log(math.exp(2.0) + 3)
  private val miss = -math.log(math.exp(2.0) + 3)
  private val tokens = Map("12" -> Vector(1, 2), "1" -> Vector(1), "3" -> Vector(3), "10" -> Vector(1, 0))

  private def answer[A](p: A ! App): A =
    val below = ModelWeigh[App, Below, A](lm)((_, _, _) => Vector(3, 0), tokens)(p)
    run(Throws.run(Tensor.handler[Below, Throws % ShapeError, A](ReferenceBackend())(below)))
      .fold(e => fail(e.message), identity)

  test("an option's score is the mean log-probability of its tokens, each after the ones before it") {
    val scores = answer(Weigh.scores[App]("q", Vector.empty, Hole("h", Vector("12", "1", "3", "10"))))
    val expected = Vector((hit + hit) / 2, hit, miss, (hit + miss) / 2)
    scores.zip(expected).foreach((got, want) => assertEqualsDouble(got, want, 1e-5))
    assertEquals(scores.size, 4)
  }
