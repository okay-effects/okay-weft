package weft.models

import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** a request a server gives the batch: the prompt's tokens, how many tokens at most, the stop tokens, how to choose */
final case class Job(id: Int, prompt: Vector[Int], max: Int, stop: Set[Int], sampling: Sampling = Sampling.greedy,
    constraint: Option[Constraint] = None)

/** THE SESSIONS EFFECT (SPEC §16): what the batch program asks of its host. `Take` the jobs that came (waiting for
 * one when nothing runs; `None` is "shut down"), `Send` a token chosen for a job, `Finish` a job. The host decides
 * what a queue, a client and a thread are; the program only asks. */
enum Sessions[X]:
  case Take(blocking: Boolean) extends Sessions[Option[List[Job]]]
  case Send(id: Int, token: Int) extends Sessions[Unit]
  case Finish(id: Int) extends Sessions[Unit]

object Sessions:
  def take[R[_]](wait: Boolean)(using In[Sessions, R]): Option[List[Job]] ! R = perform[Sessions](Take(wait))
  def send[R[_]](id: Int, token: Int)(using In[Sessions, R]): Unit ! R = perform[Sessions](Send(id, token))
  def finish[R[_]](id: Int)(using In[Sessions, R]): Unit ! R = perform[Sessions](Finish(id))

  /** what a host gives: `take(wait)` returns what is queued (blocking while `wait` and nothing is), `None` once shut
   * down and nothing is queued */
  trait Host:
    def take(wait: Boolean): Option[List[Job]]
    def send(id: Int, token: Int): Unit
    def finish(id: Int): Unit

  /** THE HANDLER OF A HOST: every request answered by `h`, in place */
  def handler[R[_], Rest[_], A](h: Host)(p: A ! R)(using Split[Sessions, R, Rest]): A ! Rest =
    handle(p, Handler.tail[Sessions, Rest, A, A](a => pure(a))(
      [X] => (op: Sessions[X]) => op match
        case Take(blocking) => h.take(blocking)
        case Send(id, token) => h.send(id, token)
        case Finish(id) => h.finish(id)))

/** CONTINUOUS BATCHING (SPEC §16): a program that serves jobs as they come. Each round it admits the jobs taken (the
 * prompt in one step, its first token chosen), then steps ALL running sequences together (`Lm.stepMany`: the weights
 * read once), chooses a token for each, sends them, and lets go of those that hit a stop token or their `max`. A job
 * joins at the next round and leaves when it ends; nothing is padded. A stop token is neither sent nor counted; a job
 * ends after `max` tokens, as `Lm.continue` does. */
object Batcher:
  def serve[R[_]](lm: Lm)(using In[Tensor, R], In[Throws % ShapeError, R], In[Sessions, R]): Unit ! R =
    /** a running job: its state after the tokens fed so far, how many it has sent, and the last one (not yet fed) */
    final case class Live(job: Job, st: lm.State, made: Int, token: Int)

    def seq[A](xs: Vector[A ! R]): Vector[A] ! R =
      xs.foldLeft(pure(Vector.empty[A]): Vector[A] ! R)((acc, x) => acc.flatMap(v => x.map(v :+ _)))
    def held(ls: Vector[Live]): List[T] = ls.toList.flatMap(l => lm.keep(l.st))

    /** a token for each row of `logits` [1, rows, vocab]: row i chosen as `rows(i)` says (a sampling, the token index, a
     * constraint if the job has one); the rows without a constraint ONE read for all of them, each row under a constraint
     * its own (`Lm.constrainedPick`: the first token it allows). `keepT`: what else the program needs (the states) */
    def choose(logits: T, rows: Vector[(Sampling, Int, Option[Constraint])], keepT: List[T]): Vector[Int] ! R =
      val vocab = logits.shape.dims(2).value.get.toInt
      def rowOf(i: Int): T ! R =
        if rows.length == 1 then pure(logits) else Tensor.slice[R](logits, List(0, i, 0), List(1, i + 1, vocab))
      val plain = rows.indices.filter(rows(_)._3.isEmpty).toVector
      val under = rows.indices.filter(rows(_)._3.nonEmpty).toVector
      for
        // the constrained rows first, while `logits` is kept for the rows that follow
        picked <- seq(under.map { i =>
          val (s, count, c) = rows(i)
          rowOf(i).flatMap(row => Lm.constrainedPick[R](row, c.get, s, count, logits :: keepT)) })
        free <-
          if plain.isEmpty then pure(Vector.empty[Int])
          else
            for
              ts <- seq(plain.map { i =>
                val (s, count, _) = rows(i)
                for
                  row <- rowOf(i)
                  a <- if s.temperature <= 0 then Tensor.argmax[R](row)
                    else Tensor.sample[R](row, s.temperature, s.topK, s.topP, s.seed + count)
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
    def settle(job: Job, st: lm.State, made: Int, token: Int): Option[Live] ! R =
      if job.stop.contains(token) then Sessions.finish[R](job.id).map(_ => None)
      else
        Sessions.send[R](job.id, token).flatMap { _ =>
          if made + 1 >= job.max then Sessions.finish[R](job.id).map(_ => None)
          else pure(Some(Live(job, st, made + 1, token))) }

    def settleAll(rows: Vector[(Job, lm.State, Int, Int)]): Vector[Live] ! R =
      rows.foldLeft(pure(Vector.empty[Live]): Vector[Live] ! R)((acc, r) =>
        acc.flatMap(v => settle(r._1, r._2, r._3, r._4).map(o => v ++ o)))

    /** the job's prompt in one step: its first token; the running sequences are kept alive through it */
    def admit(job: Job, running: Vector[Live]): Vector[Live] ! R =
      val others = held(running)
      for
        st0 <- lm.fresh[R](((job.prompt.length + job.max + 255) / 256) * 256, others)
        ids <- Tensor.ids[R](Shape(1, job.prompt.length), job.prompt*)
        r <- lm.step[R](ids, st0, others)
        t <- choose(r._1, Vector((job.sampling, 0, job.constraint)), lm.keep(r._2) ++ others)
        out <- settle(job, r._2, 0, t.head)
      yield running ++ out

    def admitAll(jobs: List[Job], running: Vector[Live]): Vector[Live] ! R = jobs match
      case Nil => pure(running)
      case j :: rest => admit(j, running).flatMap(admitAll(rest, _))

    /** one step of all running sequences together */
    def round(running: Vector[Live]): Vector[Live] ! R =
      for
        r <- lm.stepMany[R](running.map(_.token), running.map(_.st))
        (logits, sts) = r
        t <- choose(logits, running.map(l => (l.job.sampling, l.made, l.job.constraint)), sts.toList.flatMap(lm.keep))
        next <- settleAll(running.indices.toVector.map(i => (running(i).job, sts(i), running(i).made, t(i))))
      yield next

    def loop(running: Vector[Live]): Unit ! R =
      Sessions.take[R](running.isEmpty).flatMap {
        case None => pure(())
        case Some(jobs) =>
          for
            admitted <- admitAll(jobs, running)
            next <- if admitted.isEmpty then pure(admitted) else round(admitted)
            _ <- loop(next)
          yield () }
    loop(Vector.empty)
