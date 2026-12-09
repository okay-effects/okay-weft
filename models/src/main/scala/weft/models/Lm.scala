package weft.models

import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** A LANGUAGE MODEL AS A PROGRAM (SPEC §15): what every architecture gives the host, whatever its state is — a KV cache
 * (`Decoder`), a KV cache and recurrent states (`Qwen35`), pages behind an effect. The generation loop is written
 * once, here, over these members; an architecture is its `step` and its state. Nothing names a backend. */
trait Lm:
  /** the model's state between steps: a value; a fork is keeping the old one */
  type State
  /** a state for no tokens yet, room for `capacity` positions; `extra`: tensors of other states the sweep must keep */
  def fresh[R[_]](capacity: Int, extra: List[T] = Nil)(using In[Tensor, R], In[Throws % ShapeError, R]): State ! R
  /** the tokens `ids` [1, n] fed after the state's positions: the logits of the last position [1, 1, vocab] and the
   * state moved on by n. Each layer ends with a sweep: only what the next step needs is kept. `extra`: tensors of OTHER
   * states (sequences running beside this one) that the sweeps must keep too */
  def step[R[_]](ids: T, st: State, extra: List[T] = Nil)(using In[Tensor, R], In[Throws % ShapeError, R]): (T, State) ! R
  /** B SEQUENCES, ONE TOKEN EACH (SPEC §16): `tokens(i)` fed after `sts(i)`. The logits [1, B, vocab], row i of
   * sequence i, and the B states moved on by one. The meaning is B calls of `step`; the weights are read once for all
   * rows. Every state is kept alive through the sweeps of the others */
  def stepMany[R[_]](tokens: Vector[Int], sts: Vector[State])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[State]) ! R
  /** the tensors a sweep must keep for this state */
  def keep(st: State): List[T]
  /** the positions the state holds */
  def length(st: State): Int
  /** the state as it was after `len` positions, when it can go back there (a KV cache can; a recurrent state cannot,
   * except to where it is now) */
  def cut(st: State, len: Int): Option[State]

  /** GREEDY OR SAMPLED GENERATION: the prompt in one step, then one token a step until `max` tokens or a stop token.
   * Every token is sent (`Emit`) as it is chosen; the next one is chosen ON THE DEVICE and only it is read. */
  def generate[R[_]](prompt: Vector[Int], max: Int, stop: Set[Int], sampling: Sampling = Sampling.greedy)(
      using In[Tensor, R], In[Throws % ShapeError, R], In[Emit % Int, R]): Vector[Int] ! R =
    continue[R](prompt, None, max, stop, sampling).map(_._1)

  /** the same from a state that already holds some positions (`from`), the `rest` of the prompt fed after them: what a
   * turn that begins with the last turn's text does not compute again. The state after it is returned; it holds values
   * of the backend that ran it and lives until a sweep does not keep it. */
  def continue[R[_]](rest: Vector[Int], from: Option[State], max: Int, stop: Set[Int],
      sampling: Sampling = Sampling.greedy)(
      using In[Tensor, R], In[Throws % ShapeError, R], In[Emit % Int, R]): (Vector[Int], State) ! R =
    require(rest.nonEmpty, "at least one token is fed to get the next one")
    def emit(t: Int): Unit ! R = Emit.send[Int, R](t)
    def chosen(logits: T, st: State, i: Int): Int ! R =
      for
        a <- if sampling.temperature <= 0 then Tensor.argmax[R](logits)
          else Tensor.sample[R](logits, sampling.temperature, sampling.topK, sampling.topP, sampling.seed + i)
        _ <- Tensor.sweep[R]((a :: keep(st))*)
        t <- Tensor.readInts[R](a)
      yield t.head
    // a stop token ends the text: it is neither sent nor kept
    def loop(count: Int, token: Int, st: State, acc: Vector[Int]): (Vector[Int], State) ! R =
      if stop.contains(token) then pure((acc, st))
      else
        emit(token).flatMap { _ =>
          val kept = acc :+ token
          if count >= max then pure((kept, st))
          else
            for
              ids <- Tensor.ids[R](Shape(1, 1), token)
              r <- step[R](ids, st)
              t <- chosen(r._1, r._2, count)
              out <- loop(count + 1, t, r._2, kept)
            yield out }
    for
      state <- from.fold(fresh[R]((rest.length + max + 255) / 256 * 256))(pure(_))
      ids <- Tensor.ids[R](Shape(1, rest.length), rest*)
      r <- step[R](ids, state)
      first <- chosen(r._1, r._2, 0)
      out <- loop(1, first, r._2, Vector.empty)
    yield out
