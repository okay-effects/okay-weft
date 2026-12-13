package weft.app

import _root_.mlx.Mlx
import _root_.mlx.llm.Chat
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.mlx.MlxBackend
import weft.models.*

import java.nio.file.{Files, Path}
import java.util.concurrent.{ConcurrentHashMap, LinkedBlockingQueue, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

/** What a server needs of a loaded model: its name, its chat template, its stop tokens, and generation. */
trait Generator:
  def name: String
  def chat: Chat
  def stops: Set[Int]
  /** requests may be given from several threads at once and run together (a batch); else one at a time, on the one MLX thread */
  def concurrent: Boolean = false
  /** the tokens of the answer to `prompt`, each given to `onToken` (on the calling thread) as it is chosen */
  def generate(prompt: Vector[Int], max: Int, onToken: Int => Unit, sampling: Sampling = Sampling.greedy,
      reuse: Boolean = true,
      constraint: () => Option[Constraint] = () => None): Vector[Int]
  def close(): Unit

/** A MODEL SERVED TO MANY AT ONCE (SPEC §16): one thread owns the MLX backend and runs `Batcher.serve`, the Weft
 * program that steps every running request together; callers on any thread queue a job and read their tokens as the
 * batch chooses them. The host side of the `Sessions` effect is here: a queue in, a queue of events out for each job.
 *
 * Limits (SPEC §16): a prompt is prefilled `chunk` tokens a round, the running sequences stepping between the chunks; a finished request's state serves a later prompt that begins with it
 * (`reuse` is ignored, every request starts from a fresh state). */
final class BatchEngine(val name: String, val dir: Path, chunk: Int = Batcher.chunk, headroom: Int = Batcher.headroom)
    extends Generator:
  val chat: Chat = Chat.load(dir)
  private val family: LmFamily = LmFamily.parse(Files.readString(dir.resolve("config.json")))
  private val catalog = Catalog.fromDirectory(dir)
  def stops: Set[Int] = chat.stops ++ family.eos
  override def concurrent: Boolean = true

  type Row[X] = (Tensor + Throws % ShapeError + Sessions)[X]
  type Rest[X] = (Throws % ShapeError + Sessions)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  private enum Event:
    case Token(t: Int)
    case Done
    case Failed(e: Throwable)

  private val inbox = LinkedBlockingQueue[Job]()
  private val outboxes = ConcurrentHashMap[Int, LinkedBlockingQueue[Event]]()
  private val counter = AtomicInteger(0)
  @volatile private var closed = false
  /** the most tokens sent between two takes of the batch (admissions and one round): at least how many sequences ran
   * together (a measure, for tests and the bench) */
  @volatile var widest = 0

  private var sends = 0
  @volatile private var backendRef: Option[MlxBackend] = None
  private val host = new Sessions.Host:
    def take(blocking: Boolean): Option[List[Job]] =
      sends = 0
      val got = scala.collection.mutable.ListBuffer.empty[Job]
      if blocking then
        var first: Job | Null = null
        while first == null && !closed do first = inbox.poll(100, TimeUnit.MILLISECONDS)
        if first != null then got += first.nn
      val rest = java.util.ArrayList[Job]()
      inbox.drainTo(rest)
      rest.forEach(j => got += j)
      if got.isEmpty && closed && blocking then None else Some(got.toList)
    def send(id: Int, token: Int): Unit =
      sends += 1
      widest = math.max(widest, sends)
      outboxes.get(id).put(Event.Token(token))
    def finish(id: Int): Unit = outboxes.remove(id).put(Event.Done)
    def pin(ts: List[T]): Unit = backendRef.foreach(_.pinned = ts)

  private val thread = Thread.ofPlatform().daemon().name("weft-batch").unstarted(() => serveLoop())
  thread.start()

  private def serveLoop(): Unit =
    var backend: MlxBackend | Null = null
    try
      backend = MlxBackend.fromDirectory(dir)
      backendRef = Some(backend.nn)
      val result = run(Throws.run(Sessions.handler[Rest, Failing, Unit](host)(
        Tensor.handler[Row, Rest, Unit](backend.nn)(
          family.load[Row](catalog).flatMap(lm => Batcher.serve[Row](lm, chunk, headroom))))))
      result.left.foreach(e => failAll(new IllegalStateException(e.message)))
    catch case e: Throwable => failAll(e)
    finally
      if backend != null then backend.nn.close()
      Mlx.clearCache()

  /** a failed batch fails every job waiting on it, and the ones that come after */
  private def failAll(e: Throwable): Unit =
    System.err.println(s"[batch] ${name} failed: ${e.getMessage}")
    closed = true
    outboxes.forEach((_, q) => q.put(Event.Failed(e)))
    outboxes.clear()
    val rest = java.util.ArrayList[Job]()
    inbox.drainTo(rest)
    rest.forEach(_ => ())

  def generate(prompt: Vector[Int], max: Int, onToken: Int => Unit, sampling: Sampling = Sampling.greedy,
      reuse: Boolean = true,
      constraint: () => Option[Constraint] = () => None): Vector[Int] =
    if closed then throw new IllegalStateException("the batch engine is closed")
    val id = counter.incrementAndGet()
    val events = LinkedBlockingQueue[Event]()
    outboxes.put(id, events)
    inbox.put(Job(id, prompt, max, stops, sampling, constraint(), reuse))
    val made = Vector.newBuilder[Int]
    var done = false
    while !done do
      events.take() match
        case Event.Token(t) => made += t; onToken(t)
        case Event.Done => done = true
        case Event.Failed(e) => throw e
    made.result()

  def close(): Unit =
    closed = true
    thread.join(60_000)
