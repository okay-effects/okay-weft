package weft.organs.model

import okay.frames.{Choice, Hole}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.models.Lm
import weft.organs.Weigh

/**
 * THE `Weigh` EFFECT ON A MODEL: an option's score is the mean log-probability of its tokens after the context. The
 * context is fed once; every option goes on from that state (a state is a value). Backend-free: a program over the
 * `Tensor` effect. The handler sweeps, so tensors of a surrounding program must not be live across a weighing.
 */
object ModelWeigh:
  def apply[R[_], Rest[_], A](lm: Lm)(context: (String, Vector[Choice], Hole) => Vector[Int],
      option: String => Vector[Int])(p: A ! R)(using Split[Weigh, R, Rest], In[Tensor, Rest],
      In[Throws % ShapeError, Rest]): A ! Rest =
    handle(p, Handler.general[Weigh, Rest, A, A](a => pure(a))([X] => (op: Weigh[X], k: X => A ! Rest) => op match
      case Weigh.Scores(text, chosen, hole) =>
        scores[Rest](lm, context(text, chosen, hole), hole.options.map(option)).flatMap(k)))

  /** each option's mean log-probability per token, in the options' order */
  def scores[R[_]](lm: Lm, context: Vector[Int], options: Vector[Vector[Int]])(
      using In[Tensor, R], In[Throws % ShapeError, R]): Vector[Double] ! R =
    require(context.nonEmpty && options.forall(_.nonEmpty), "a context and every option have at least one token")
    val capacity = (context.size + options.map(_.size).maxOption.getOrElse(0) + 255) / 256 * 256

    /** the probabilities [1, 1, vocab] of the next token */
    def next(logits: T): T ! R =
      Tensor.cast[R](logits, DType.F32).flatMap(Tensor.softmax[R](_))

    def logProb(probabilities: T, token: Int): Double ! R =
      for
        at <- Tensor.ids[R](Shape(1, 1, 1), token)
        picked <- Tensor.takeAlong[R](probabilities, at)
        p <- Tensor.read[R](picked)
      yield math.log(math.max(p.head, 1e-30f).toDouble)

    for
      fresh <- lm.fresh[R](capacity)
      ids <- Tensor.ids[R](Shape(1, context.size), context*)
      fed <- lm.step[R](ids, fresh)
      first <- next(fed._1)
      held = first :: lm.keep(fed._2)
      out <- options.foldLeft(pure(Vector.empty[Double]): Vector[Double] ! R) { (acc, tokens) =>
        def walk(i: Int, st: lm.State, probabilities: T, sum: Double): Double ! R =
          logProb(probabilities, tokens(i)).flatMap { lp =>
            if i + 1 == tokens.size then pure((sum + lp) / tokens.size)
            else
              for
                one <- Tensor.ids[R](Shape(1, 1), tokens(i))
                r <- lm.step[R](one, st, held)
                p <- next(r._1)
                mean <- walk(i + 1, r._2, p, sum + lp)
              yield mean
          }
        acc.flatMap(done => walk(0, fed._2, first, 0.0).map(done :+ _))
      }
    yield out
