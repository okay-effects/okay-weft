        // widening: 64, 2048, 16384, the whole vocabulary (each read of all of it is megabytes of garbage a step)
        if ok.nonEmpty || n >= vocab then pure(ok)
        else viable(math.min(if n < 2048 then 2048 else if n < 16384 then 16384 else vocab, vocab)) }package weft.models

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
  /** `step`, with the logits of EVERY fed position [1, n, vocab] (to verify guesses of the next tokens). A model that
   * cannot says so by `canVerify = false`, and the generation loop never guesses */
  def canVerify: Boolean = false
  def stepAll[R[_]](ids: T, st: State, extra: List[T] = Nil)(using In[Tensor, R], In[Throws % ShapeError, R]): (T, State) ! R =
    Throws.raise[ShapeError, R](ShapeError("this model does not verify guesses"))
  /** DRAFTS FROM THE MODEL ITSELF (a head that guesses the token after the next one): the up-to-`k` tokens likely to
   * follow `next`, the token chosen after the state's positions and not yet fed, and the state with what the head read
   * moved on. The model's own steps verify them; a model without a head guesses nothing */
  def canDraft: Boolean = false
  def draft[R[_]](st: State, next: Int, k: Int, extra: List[T])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (Vector[Int], State) ! R = pure((Vector.empty, st))
  /** THE STATE ON THE DISK: the state as named tensors (only the positions it holds) and text, and back. A model that
   * cannot says so (`None`); the host writes them (`Tensor.save`) and reads them (`Tensor.load`) */
  def snapshot[R[_]](st: State)(using In[Tensor, R], In[Throws % ShapeError, R]): Option[(List[(String, T)], Map[String, String])] ! R =
    pure(None)
  def restore[R[_]](named: Map[String, T], meta: Map[String, String])(
      using In[Tensor, R], In[Throws % ShapeError, R]): Option[State] ! R = pure(None)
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
      sampling: Sampling = Sampling.greedy, history: Vector[Int] = Vector.empty, guess: Int = 0, drafts: Int = 0, extra: List[T] = Nil,
      checkpoint: State => Unit = _ => (), constraint: Option[Constraint] = None)(
      using In[Tensor, R], In[Throws % ShapeError, R], In[Emit % Int, R]): (Vector[Int], State) ! R =
    require(rest.nonEmpty, "at least one token is fed to get the next one")
    var pinned: List[T] = extra
    def emit(t: Int): Unit ! R = Emit.send[Int, R](t)
    /** UNDER A CONSTRAINT (`Lm.constrainedPick`): the draw is the first token the constraint allows */
    def constrained(logits: T, st: State, i: Int, c: Constraint): Int ! R =
      Lm.constrainedPick[R](logits, c, sampling, i, keep(st) ++ pinned)
    /** a token for the logits, with the penalties of everything generated so far (`counts`) taken off first */
    def chosen(logits: T, st: State, i: Int, counts: Map[Int, Int]): Int ! R =
      Lm.penalized[R](logits, counts, sampling).flatMap { l =>
        if constraint.isDefined then constrained(l, st, i, constraint.get)
        else
          for
            a <- if sampling.temperature <= 0 then Tensor.argmax[R](l)
              else Tensor.sample[R](l, sampling.temperature, sampling.topK, sampling.topP, sampling.seed + i)
            _ <- Tensor.sweep[R]((a :: keep(st) ++ pinned)*)
            t <- Tensor.readInts[R](a)
          yield t.head }
    // a stop token ends the text: it is neither sent nor kept
    // guesses are verified greedily on the raw logits: with penalties the choice is not that argmax
    val speculating = (guess > 0 || drafts > 0) && sampling.temperature <= 0 && canVerify && constraint.isEmpty &&
      sampling.presencePenalty == 0f && sampling.frequencyPenalty == 0f
    def loop(count: Int, token: Int, st: State, acc: Vector[Int],
        counts: Map[Int, Int]): (Vector[Int], State) ! R =
      if stop.contains(token) then pure((acc, st))
      else
        emit(token).flatMap { _ =>
          val kept = acc :+ token
          if count >= max then pure((kept, st))
          else
            // GUESSES (greedy only): what followed the last time these tokens stood in the text, taken as the next tokens
            val guesses =
              if !speculating then Vector.empty
              else Lm.lookup(history ++ rest ++ kept, math.min(guess, max - count - 1)).takeWhile(!stop.contains(_))
            def plain(st1: State): (Vector[Int], State) ! R =
              for
                ids <- Tensor.ids[R](Shape(1, 1), token)
                r <- step[R](ids, st1, pinned)
                t <- chosen(r._1, r._2, count, counts)
                out <- loop(count + 1, t, r._2, kept, Lm.counted(counts, t))
              yield out
            if guesses.nonEmpty then verify(count, token, guesses, st, kept, counts)
            else if speculating && drafts > 0 && canDraft && max - count - 1 > 0 then
              // nothing in the text to guess from: the model's own head guesses
              draft[R](st, token, math.min(drafts, max - count - 1), pinned).flatMap { (g, st1) =>
                val gs = g.takeWhile(!stop.contains(_))
                if gs.isEmpty then plain(st1) else verify(count, token, gs, st1, kept, counts) }
            else plain(st) }
    // the token and its guesses fed in one pass; the model's own choice at each position says how many guesses were right.
    // A state is a value: the old one is still there to feed again just the right ones when some were wrong
    // guesses run only when no penalty is set (`speculating`), so `counts` goes on unchanged
    def verify(count: Int, token: Int, guesses: Vector[Int], st: State, kept: Vector[Int],
        counts: Map[Int, Int]): (Vector[Int], State) ! R =
      for
        ids <- Tensor.ids[R](Shape(1, 1 + guesses.length), (token +: guesses)*)
        r <- stepAll[R](ids, st, keep(st) ++ pinned)
        pred <- Tensor.argmax[R](r._1)
        _ <- Tensor.sweep[R]((pred :: keep(r._2) ++ keep(st) ++ pinned)*)
        p <- Tensor.readInts[R](pred)
        right = guesses.zip(p).takeWhile(_ == _).length
        accepted = guesses.take(right)
        _ = if sys.env.contains("WEFT_TRACE") then println(s"verify: guessed ${guesses.length} right $right")
        next <-
          if right == guesses.length then pure(r._2)
          else
            for
              again <- Tensor.ids[R](Shape(1, 1 + right), (token +: accepted)*)
              s2 <- step[R](again, st, pinned)
            yield s2._2
        _ <- accepted.foldLeft(pure(()): Unit ! R)((a, t) => a.flatMap(_ => emit(t)))
        out <- loop(count + right + 1, p(right), next, kept ++ accepted, counts)
      yield out
    for
      state <- from.fold(fresh[R]((rest.length + max + 255) / 256 * 256, extra))(pure(_))
      // a long prompt is fed in pieces (the state is a value that goes on from where it is): what a piece makes in
      // between (an adapter's gathered matrices, attention's scores) is given back before the next, so the peak
      // memory is a piece's, not the prompt's
      fed <- Lm.pieces(rest).init.foldLeft(pure(state): State ! R) { (acc, piece) =>
        for
          st <- acc
          pids <- Tensor.ids[R](Shape(1, piece.length), piece*)
          r <- step[R](pids, st, pinned)
          _ <- Tensor.sweep[R]((keep(r._2) ++ pinned)*)
        yield r._2 }
      last = Lm.pieces(rest).last
      ids <- Tensor.ids[R](Shape(1, last.length), last*)
      r <- step[R](ids, fed, pinned)
      _ = { checkpoint(r._2); pinned = extra ++ keep(r._2) }
      first <- chosen(r._1, r._2, 0, Map.empty)
      out <- loop(1, first, r._2, Vector.empty, Lm.counted(Map.empty, first))
    yield out

object Lm:
  /** the most tokens of a prompt fed in one pass (`WEFT_PREFILL_CHUNK`, default 2048) */
  def prefillChunk: Int = sys.env.get("WEFT_PREFILL_CHUNK").flatMap(_.toIntOption).filter(_ > 0).getOrElse(2048)

  /** the prompt in pieces of at most `prefillChunk` (never none: the last one makes the first token) */
  def pieces(rest: Vector[Int]): List[Vector[Int]] = rest.grouped(prefillChunk).toList

  /** how many times each generated token appeared, after one more `t` (the penalties' counts, kept as tokens come so
   * a step does not scan the whole history again) */
  def counted(counts: Map[Int, Int], t: Int): Map[Int, Int] = counts.updated(t, counts.getOrElse(t, 0) + 1)

  /** THE LOGITS WITH OPENAI'S PENALTIES for what was generated: a token that appeared loses `presencePenalty` once and
   * `frequencyPenalty` per occurrence. `counts` is `counted` over the tokens generated so far. No penalty set: the
   * logits as they are, no node added. The vocabulary-sized vector is built on the host, so a run with penalties pays
   * one upload a step; keeping it on the device would need it kept through every sweep (a state the loops do not
   * carry) for a gain only a penalty-using run pays */
  def penalized[R[_]](logits: T, counts: Map[Int, Int], s: Sampling)(
      using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    val vocab = logits.shape.dims.last.value.map(_.toInt).getOrElse(0)
    if (s.presencePenalty == 0f && s.frequencyPenalty == 0f) || vocab <= 0 || counts.isEmpty then pure(logits)
    else
      val loss = Array.fill(vocab)(0f)
      counts.foreach((t, c) => if t >= 0 && t < vocab then loss(t) -= s.presencePenalty + s.frequencyPenalty * c)
      for
        x <- if logits.ty.dtype == DType.F32 then pure(logits) else Tensor.cast[R](logits, DType.F32)
        p <- Tensor.const[R](Shape(vocab), loss.toSeq*)
        out <- Tensor.add[R](x, p)
      yield out

  /** A TOKEN UNDER A CONSTRAINT: the likeliest tokens by their logits (widening: 64, 2048, the whole vocabulary), the first
   * that the constraint allows is the draw (greedy), or a draw among the first allowed (temperature). `keepAll`: what the
   * sweep after reading must keep (the states of every sequence running, and `logits` when more rows are to be read) */
  def constrainedPick[R[_]](logits: T, c: Constraint, sampling: Sampling, i: Int, keepAll: List[T])(
      using In[Tensor, R], In[Throws % ShapeError, R]): Int ! R =
    val vocab = logits.shape.dims.last.value.map(_.toInt).getOrElse(0)
    /** the candidates as two primitive arrays (token ids, their logits): the whole vocabulary is 248k of them, and
     * boxed pairs for each, a step, a row made tens of MB of garbage that the collector let the heap grow for */
    def ranked(n: Int): (Array[Int], Array[Float]) ! R =
      if n >= vocab then Tensor.read[R](logits).map(v => (Array.range(0, v.length), v.toArray))
      else
        for
          idx <- Tensor.topK[R](logits, n)
          vals <- Tensor.takeAlong[R](logits, idx)
          is <- Tensor.readInts[R](idx)
          vs <- Tensor.read[R](vals)
        yield (is.toArray, vs.toArray)
    /** the positions by logit, largest first, the smaller position first among equals: one primitive sort of keys
     * (the logit's bits ordered, then the position) */
    def order(vs: Array[Float]): Array[Long] =
      val keys = Array.tabulate(vs.length) { p =>
        val b = java.lang.Float.floatToIntBits(vs(p))
        val asc = if b < 0 then ~b else b | Int.MinValue
        (((~asc).toLong & 0xFFFFFFFFL) << 32) | p.toLong }
      java.util.Arrays.sort(keys)
      keys
    def viable(n: Int): Vector[(Int, Float)] ! R =
      ranked(n).flatMap { (ids, vs) =>
        val keys = order(vs)
        val found = Vector.newBuilder[(Int, Float)]
        var have = 0
        var k = 0
        while have < 40 && k < keys.length do
          val p = (keys(k) & 0xFFFFFFFFL).toInt
          if c.allows(ids(p)) then
            found += ((ids(p), vs(p)))
            have += 1
          k += 1
        val ok = found.result()
        if ok.nonEmpty || n >= vocab then pure(ok) else viable(math.min(if n < 2048 then 2048 else if n < 16384 then 16384 else vocab, vocab)) }
    for
      ok <- viable(math.min(64, vocab))
      _ <- Tensor.sweep[R](keepAll*)
    yield
      if ok.isEmpty then throw new IllegalStateException("the constraint allows no token (a dead end of its grammar)")
      val pick =
        if sampling.temperature <= 0 then ok.head._1
        else
          val top = ok.head._2
          val w = ok.map((_, x) => math.exp((x - top) / sampling.temperature))
          var r = new java.util.Random(sampling.seed + i).nextDouble() * w.sum
          ok.zip(w).find { case (_, wi) => r -= wi; r <= 0 }.map(_._1._1).getOrElse(ok.head._1)
      c.commit(pick)
      pick

  /** GUESSES FROM THE TEXT ITSELF (prompt lookup): the most recent earlier place where the last `n` tokens stood, and
   * the up-to-`k` tokens that followed it there. The longest match first (`n` from 4 down to `least`). Nothing is
   * guessed when nothing matches — most prose; code, quotes and edits repeat their own context */
  def lookup(text: Vector[Int], k: Int, least: Int = 3): Vector[Int] =
    if k <= 0 then Vector.empty
    else
      val len = text.length
      (4 to least by -1).iterator.map { n =>
        if len <= n then Vector.empty
        else
          val tail = text.takeRight(n)
          val at = (len - n - 1 to 0 by -1).find(i => text.slice(i, i + n) == tail)
          at.fold(Vector.empty[Int])(i => text.slice(i + n, math.min(i + n + k, len)))
      }.find(_.nonEmpty).getOrElse(Vector.empty)
