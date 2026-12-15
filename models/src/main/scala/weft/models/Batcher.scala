package weft.models

import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** a request a server gives the batch: the prompt's tokens, how many tokens at most, the stop tokens, how to choose */
final case class Job(id: Int, prompt: Vector[Int], max: Int, stop: Set[Int], sampling: Sampling = Sampling.greedy,
    constraint: Option[Constraint] = None, reuse: Boolean = true)

/** THE SESSIONS EFFECT (SPEC §16): what the batch program asks of its host. `Take` the jobs that came (waiting for
 * one when nothing runs; `None` is "shut down"), `Send` a token chosen for a job, `Finish` a job. The host decides
 * what a queue, a client and a thread are; the program only asks. */
enum Sessions[X]:
  case Take(blocking: Boolean) extends Sessions[Option[List[Job]]]
  case Send(id: Int, token: Int) extends Sessions[Unit]
  case Finish(id: Int) extends Sessions[Unit]
  /** the tensors the host must keep alive beside the program's own sweeps (replaces the last set) */
  case Pin(ts: List[T]) extends Sessions[Unit]

object Sessions:
  def take[R[_]](wait: Boolean)(using In[Sessions, R]): Option[List[Job]] ! R = perform[Sessions](Take(wait))
  def send[R[_]](id: Int, token: Int)(using In[Sessions, R]): Unit ! R = perform[Sessions](Send(id, token))
  def finish[R[_]](id: Int)(using In[Sessions, R]): Unit ! R = perform[Sessions](Finish(id))
  def pin[R[_]](ts: List[T])(using In[Sessions, R]): Unit ! R = perform[Sessions](Pin(ts))

  /** what a host gives: `take(wait)` returns what is queued (blocking while `wait` and nothing is), `None` once shut
   * down and nothing is queued */
  trait Host:
    def take(wait: Boolean): Option[List[Job]]
    def send(id: Int, token: Int): Unit
    def finish(id: Int): Unit
    def pin(ts: List[T]): Unit

  /** THE HANDLER OF A HOST: every request answered by `h`, in place */
  def handler[R[_], Rest[_], A](h: Host)(p: A ! R)(using Split[Sessions, R, Rest]): A ! Rest =
    handle(p, Handler.tail[Sessions, Rest, A, A](a => pure(a))(
      [X] => (op: Sessions[X]) => op match
        case Take(blocking) => h.take(blocking)
        case Send(id, token) => h.send(id, token)
        case Finish(id) => h.finish(id)
        case Pin(ts) => h.pin(ts)))

/** CONTINUOUS BATCHING (SPEC §16): a program that serves jobs as they come. Each round it admits the jobs taken (the
 * prompt in one step, its first token chosen), then steps ALL running sequences together (`Lm.stepMany`: the weights
 * read once), chooses a token for each, sends them, and lets go of those that hit a stop token or their `max`. A job
 * joins at the next round and leaves when it ends; nothing is padded. A stop token is neither sent nor counted; a job
 * ends after `max` tokens, as `Lm.continue` does. */
object Batcher:
  /** the most prompt tokens fed in one go while others run (`WEFT_BATCH_CHUNK`, default 512) */
  def chunk: Int = sys.env.get("WEFT_BATCH_CHUNK").flatMap(_.toIntOption).filter(_ > 0).getOrElse(512)

  /** the most tokens the finished requests' states may hold for later prompts (`WEFT_BATCH_PREFIX_TOKENS`, 20000) */
  def prefixTokens: Int = sys.env.get("WEFT_BATCH_PREFIX_TOKENS").flatMap(_.toIntOption).getOrElse(20000)

  /** the memory the finished requests' states may hold (`WEFT_BATCH_PREFIX_GB`, default 1): a state's size is its tensors',
   * and a model with a recurrent part (Qwen3.5) holds a fixed amount per state however short the prompt was, so a
   * count of tokens does not bound it (40 short requests held ~8 GB of a 4B on the shared gateway) */
  def prefixBytes: Long = (sys.env.get("WEFT_BATCH_PREFIX_GB").flatMap(_.toDoubleOption).getOrElse(1.0) * (1L << 30)).toLong

  /** the positions a new sequence's key buffers hold beyond its prompt (`WEFT_BATCH_HEADROOM`, default 1024); they grow
   * (256 at a time) when the answer needs more. Before, a sequence got room for all of `max_tokens` at once: 1.1 GB of
   * a 4B for a request that asked for 34000, whatever it wrote — seven of them held 8 GB and slowed the machine */
  def headroom: Int = sys.env.get("WEFT_BATCH_HEADROOM").flatMap(_.toIntOption).filter(_ > 0).getOrElse(1024)

  /** the prompt tokens not fed because a cached state held them, since the start (a measure, for tests and the bench) */
  val reusedTokens = java.util.concurrent.atomic.AtomicLong(0)

  /** the jobs that took the state of a prompt being fed, the same as theirs, instead of feeding it again (`n` answers to
   * one prompt: the prompt is read once), since the start */
  val twinJobs = java.util.concurrent.atomic.AtomicLong(0)

  /** twins on or off (`WEFT_BATCH_TWINS=0` off): to compare the answers with and without them */
  @volatile var twinsOn: Boolean = sys.env.get("WEFT_BATCH_TWINS").forall(_ != "0")

  def serve[R[_]](lm: Lm, chunk: Int = Batcher.chunk, room: Int = Batcher.headroom)(
      using In[Tensor, R], In[Throws % ShapeError, R], In[Sessions, R]): Unit ! R =
    /** a running job: its state after the tokens fed so far, how many it has sent, the last one (not yet fed), and how
     * many times each sent token appeared (the penalties' counts) */
    final case class Live(job: Job, st: lm.State, made: Int, token: Int, sent: Vector[Int] = Vector.empty,
        counts: Map[Int, Int] = Map.empty)
    /** a finished sequence's state with the tokens it holds: what a later prompt that begins with them need not feed again */
    final case class Entry(tokens: Vector[Int], st: lm.State)
    var cache = Vector.empty[Entry]
    def cached: List[T] = cache.toList.flatMap(e => lm.keep(e.st))
    /** a finished job's state goes to the cache (the oldest leave past `WEFT_BATCH_PREFIX_TOKENS` tokens held) */
    def remember(job: Job, st: lm.State, sent: Vector[Int]): Unit =
      if job.reuse then
        val held = (job.prompt ++ sent).take(lm.length(st))
        cache = cache :+ Entry(held, st)
        def bytes: Long = cached.distinctBy(_.id).map(Bytes.tensor).sum
        while cache.length > 1 && (cache.map(_.tokens.length).sum > Batcher.prefixTokens || bytes > Batcher.prefixBytes) do
          cache = cache.tail

    def seq[A](xs: Vector[A ! R]): Vector[A] ! R =
      xs.foldLeft(pure(Vector.empty[A]): Vector[A] ! R)((acc, x) => acc.flatMap(v => x.map(v :+ _)))
    def held(ls: Vector[Live]): List[T] = ls.toList.flatMap(l => lm.keep(l.st))

    /** a token for each row of `logits` [1, rows, vocab]: row i chosen as `rows(i)` says (a sampling, the token index, a
     * constraint if the job has one, the counts of the tokens it sent for the penalties); the rows without a constraint
     * ONE read for all of them, each row under a constraint its own (`Lm.constrainedPick`: the first token it allows).
     * `keepT`: what else the program needs (the states) */
    def choose(logits: T, rows: Vector[(Sampling, Int, Option[Constraint], Map[Int, Int])],
        keepT: List[T]): Vector[Int] ! R =
      val vocab = logits.shape.dims(2).value.get.toInt
      def rowOf(i: Int): T ! R =
        if rows.length == 1 then pure(logits) else Tensor.slice[R](logits, List(0, i, 0), List(1, i + 1, vocab))
      val plain = rows.indices.filter(rows(_)._3.isEmpty).toVector
      val under = rows.indices.filter(rows(_)._3.nonEmpty).toVector
      for
        // the constrained rows first, while `logits` is kept for the rows that follow
        picked <- seq(under.map { i =>
          val (s, count, c, counts) = rows(i)
          rowOf(i).flatMap(row => Lm.penalized[R](row, counts, s)
            .flatMap(l => Lm.constrainedPick[R](l, c.get, s, count, logits :: keepT))) })
        free <-
          if plain.isEmpty then pure(Vector.empty[Int])
          else
            for
              ts <- seq(plain.map { i =>
                val (s, count, _, counts) = rows(i)
                for
                  row <- rowOf(i)
                  l <- Lm.penalized[R](row, counts, s)
                  a <- if s.temperature <= 0 then Tensor.argmax[R](l)
                    else Tensor.sample[R](l, s.temperature, s.topK, s.topP, s.seed + count)
                yield a })
              all <- if ts.length == 1 then pure(ts.head) else Tensor.concat[R](ts.toList, 1)
              _ <- Tensor.sweep[R]((all :: keepT)*)
              v <- Tensor.readInts[R](all)
            yield v
      yield
        val out = new Array[Int](rows.length)
        under.zip(picked).foreach((i, t) => out(i) = t)
        plain.zip(free).foreach((i, t) => out(i) = t)
        out.toVector


    /** a job that has chosen `token` after `made` sent: ended (a stop token, or `max` sent) or running on */
    def settle(job: Job, st: lm.State, made: Int, token: Int, sent: Vector[Int],
        counts: Map[Int, Int]): Option[Live] ! R =
      if job.stop.contains(token) then
        remember(job, st, sent)
        Sessions.finish[R](job.id).map(_ => None)
      else
        Sessions.send[R](job.id, token).flatMap { _ =>
          if made + 1 >= job.max then
            remember(job, st, sent :+ token)
            Sessions.finish[R](job.id).map(_ => None)
          else pure(Some(Live(job, st, made + 1, token, sent :+ token, Lm.counted(counts, token)))) }

    def settleAll(rows: Vector[(Job, lm.State, Int, Int, Vector[Int], Map[Int, Int])]): Vector[Live] ! R =
      rows.foldLeft(pure(Vector.empty[Live]): Vector[Live] ! R)((acc, r) =>
        acc.flatMap(v => settle(r._1, r._2, r._3, r._4, r._5, r._6).map(o => v ++ o)))

    /** a job whose prompt is being fed: its state after `fed` tokens of it, and its TWINS: the jobs with the same prompt
     * that came while it was fed, which feed nothing and take the state it reaches */
    final case class Pend(job: Job, st: lm.State, fed: Int, twins: Vector[Job] = Vector.empty)
    def pinned(ps: Vector[Pend]): List[T] = ps.toList.flatMap(p => lm.keep(p.st))

    /** the longest prefix of `job`'s prompt a cached state holds (at least one token is left to feed); the entry leaves the
     * cache (one owner: the job's own state goes back when it ends) */
    def reusable(job: Job): Option[(Entry, lm.State, Int)] =
      if !job.reuse then None
      else
        val last = job.prompt.length - 1
        cache.iterator.map(e => e -> e.tokens.zip(job.prompt).takeWhile(_ == _).length.min(last)).filter(_._2 > 0).toVector
          .sortBy(-_._2).iterator.flatMap((e, c) => lm.cut(e.st, c).map(s => (e, s, c))).nextOption()

    /** the jobs that came, each with a state: a cached one that holds the start of its prompt, else one for no tokens. A
     * job whose prompt is the very prompt of one still being fed (those waiting, or that came before it in this round) is
     * its twin: the one it joins is returned changed. Returns the waiting ones and the new ones */
    def enter(jobs: List[Job], running: Vector[Live], waiting: Vector[Pend]): (Vector[Pend], Vector[Pend]) ! R =
      type Both = (Vector[Pend], Vector[Pend])
      jobs.foldLeft(pure((waiting, Vector.empty[Pend])): Both ! R)((both, job) =>
        both.flatMap { (old, v) =>
          def same(p: Pend): Boolean = p.job.prompt.length == job.prompt.length && p.job.prompt == job.prompt
          val inOld = if Batcher.twinsOn then old.indexWhere(same) else -1
          val inNew = if Batcher.twinsOn then v.indexWhere(same) else -1
          if inOld >= 0 then
            Batcher.twinJobs.incrementAndGet()
            pure((old.updated(inOld, old(inOld).copy(twins = old(inOld).twins :+ job)), v))
          else if inNew >= 0 then
            Batcher.twinJobs.incrementAndGet()
            pure((old, v.updated(inNew, v(inNew).copy(twins = v(inNew).twins :+ job))))
          else entered(job, running, v).map(v2 => (old, v2)) })

    /** one job that came, as a pending one (a cached state that holds the start of its prompt, else a fresh one) */
    def entered(job: Job, running: Vector[Live], v: Vector[Pend]): Vector[Pend] ! R =
        reusable(job) match
          case Some((e, s, c)) =>
            cache = cache.filterNot(_ eq e)
            Batcher.reusedTokens.addAndGet(c)
            pure(v :+ Pend(job, s, c))
          case None =>
            // room for the prompt and a little more, not for `max`: the buffers grow as the answer does (`ensure`), and a
            // client that asks for 34000 tokens of thinking is not paid 1 GB of key buffers at once — nor are the other
            // rows, which a batched step grows to the largest one's
            lm.fresh[R](((job.prompt.length + math.min(job.max, room) + 255) / 256) * 256, held(running) ++ pinned(v))
              .map(st => v :+ Pend(job, st, 0))

    /** CHUNKED PREFILL: the next `chunk` tokens of the first waiting prompt, one round of the running sequences between
     * two chunks (a long prompt stalls the others for a chunk, not for the whole prompt). The last chunk gives the
     * job's first token and it joins the running; the waiting states are pinned (the backend keeps them through the
     * sweeps of the round) */
    def advance(pending: Vector[Pend], running: Vector[Live]): (Vector[Pend], Vector[Live]) ! R =
      val p = pending.head
      val rest = pending.tail
      val others = held(running)
      val piece = p.job.prompt.slice(p.fed, p.fed + chunk)
      for
        _ <- Sessions.pin[R](pinned(rest) ++ cached)
        ids <- Tensor.ids[R](Shape(1, piece.length), piece*)
        r <- lm.step[R](ids, p.st, others)
        done = p.fed + piece.length >= p.job.prompt.length
        out <-
          if done then
            // the job and its twins each draw a first token from the same logits, and go on with the one state (a state is
            // a value: a step makes a new one, so they do not disturb each other)
            def first(js: Vector[Job], acc: Vector[Live]): Vector[Live] ! R =
              js.headOption match
                case None => pure(acc)
                case Some(job) =>
                  val more = js.tail.nonEmpty
                  for
                    t <- choose(r._1, Vector((job.sampling, 0, job.constraint, Map.empty)),
                      lm.keep(r._2) ++ others ++ (if more then List(r._1) else Nil))
                    l <- settle(job, r._2, 0, t.head, Vector.empty, Map.empty)
                    out <- first(js.tail, acc ++ l)
                  yield out
            first(p.job +: p.twins, Vector.empty).map(ls => (rest, running ++ ls))
          else pure((p.copy(st = r._2, fed = p.fed + piece.length) +: rest, running))
      yield out

    /** one step of all running sequences together */
    def round(running: Vector[Live]): Vector[Live] ! R =
      for
        r <- lm.stepMany[R](running.map(_.token), running.map(_.st))
        (logits, sts) = r
        t <- choose(logits, running.map(l => (l.job.sampling, l.made, l.job.constraint, l.counts)),
          sts.toList.flatMap(lm.keep))
        next <- settleAll(running.indices.toVector.map(i =>
          (running(i).job, sts(i), running(i).made, t(i), running(i).sent, running(i).counts)))
      yield next

    def loop(pending: Vector[Pend], running: Vector[Live]): Unit ! R =
      Sessions.take[R](running.isEmpty && pending.isEmpty).flatMap {
        case None => pure(())
        case Some(jobs) =>
          for
            came <- enter(jobs, running, pending)
            queue = came._1 ++ came._2
            moved <- if queue.isEmpty then pure((queue, running)) else advance(queue, running)
            (waiting, running1) = moved
            _ <- Sessions.pin[R](pinned(waiting) ++ cached)
            next <- if running1.isEmpty then pure(running1) else round(running1)
            _ <- Sessions.pin[R](pinned(waiting) ++ cached)
            _ <- loop(waiting, next)
          yield () }
    loop(Vector.empty, Vector.empty)
