package weft.llm

import okay.llm.{Ask, Llm, Timing}
import weft.app.{BatchEngine, Engine, Generator}

import java.nio.file.Path
import java.util.concurrent.{Executors, LinkedBlockingQueue}

/** A WEFT MODEL AS OKAY-LLM'S BACKEND (SPEC §14): the model `Engine` runs (the Weft program of `Decoder` on a Weft
 * backend) answers okay-llm's `Llm` effect, so okay-mlx's gateway, its agents and anything else written against
 * `Llm.Backend` can use a model run by Weft — and a Weft program can be the model behind them. Neither project
 * contains the other: okay-llm and okay-mlx do not know Weft; Weft's core does not know okay-llm. This module is the
 * only place that knows both.
 *
 * Honest limits: `quote` (constrained output) is not implemented here, and `format` only for the named grammars
 * (`plan`, `prog`): the answer is the model's own otherwise. */
final class WeftBackend(open: () => Generator) extends Llm.Backend:
  // MLX streams belong to the thread that made them: the model is loaded, and every generation runs, on this one
  private val mlx = Executors.newSingleThreadExecutor(r => Thread.ofPlatform().daemon().name("weft-mlx").unstarted(r))
  val engine: Generator = mlx.submit(() => open()).get()
  // a generator that batches takes its requests from any thread (they run TOGETHER inside it); the others one at a time on
  // the MLX thread
  private val pool = Executors.newCachedThreadPool(r => Thread.ofPlatform().daemon().name("weft-request").unstarted(r))
  private def reused: Int = engine match
    case e: Engine => e.reused
    case _ => 0
  def name: String = engine.name

  /** frees the model */
  def shutdown(): Unit =
    if engine.concurrent then engine.close() else mlx.submit[Unit](() => engine.close()).get()
    pool.shutdown()
    mlx.shutdown()

  /** the characters of each token, decoded once for the engine: a grammar asks for them over thousands of tokens at every
   * step of every request, and each decode (and a table of them a request) was megabytes of garbage a step */
  private val tokenTexts = java.util.concurrent.ConcurrentHashMap[Int, String]()
  private def tokenText(t: Int): String = tokenTexts.computeIfAbsent(t, k => engine.chat.tokenizer.decode(Vector(k)))

  private def prompt(ask: Ask): Vector[Int] =
    val kwargs = Map[String, Any]("enable_thinking" -> ask.thinking, "preserve_thinking" -> true)
    engine.chat.prompt(Ask.systemFirst(ask.messages), ask.tools, kwargs).toVector

  def count(ask: Ask): Int = prompt(ask).length

  def start(ask: Ask): Llm.Generation = new Llm.Generation:
    private val tokens = prompt(ask)
    private val queue = LinkedBlockingQueue[Either[Throwable, Option[String]]]()
    @volatile private var whole = ""
    @volatile private var made = 0
    @volatile private var stopped = false
    @volatile private var firstAt = 0L
    @volatile private var endAt = 0L
    private val began = System.nanoTime()
    private val s = ask.sampling
    /** `response_format: {"type": "weft_grammar", "name": "plan"}` (SPEC §17.6), `"prog"` (§17.8), `"options"` or
     * `"schema"`: the grammar of that name decodes the answer; the plan's `kind` is the answer's kind, the options' are
     * its symbols (comma separated), the schema's a type as JSON or a list of them (`loop.TyJson`) */
    private val grammar: () => Option[weft.Constraint] = () =>
      def text(t: Int): String = tokenText(t)
      val kind = ask.format.flatMap(f => f.field("kind")).map(_.string).getOrElse("")
      ask.format.filter(f => f.field("type").exists(_.string == "weft_grammar")).flatMap { f =>
        f.field("name").map(_.string).getOrElse("") match
          case "plan" => Some(weft.graph.PlanConstraint(text, engine.stops, kind))
          case "prog" => Some(weft.graph.ProgConstraint(text, engine.stops))
          case "options" =>
            val os = kind.split(",", -1).toVector.filter(_.nonEmpty)
            if os.isEmpty then None else Some(weft.graph.OptionsConstraint(text, engine.stops, os))
          case "schema" => weft.graph.loop.TyJson.mode(kind).toOption
            .map(m => weft.graph.ModeConstraint(text, engine.stops, m))
          case _ => None
      }
    private val sampling = WeftBackend.sampling(s)
    private val worker = (if engine.concurrent then pool else mlx).submit[Unit] { () =>
      try
        val ids = Vector.newBuilder[Int]
        var shown = ""
        val out = engine.generate(tokens, ask.maxTokens, sampling = sampling, reuse = s.seed.isEmpty, constraint = grammar, onToken = { t =>
          if firstAt == 0L then firstAt = System.nanoTime()
          ids += t
          made += 1
          val text = engine.chat.tokenizer.decode(ids.result())
          // a character cut in the middle of its bytes is given when it is whole
          if !text.endsWith("�") && text.length > shown.length then
            queue.put(Right(Some(text.substring(shown.length))))
            shown = text })
        whole = engine.chat.tokenizer.decode(out)
        stopped = out.length < ask.maxTokens
        endAt = System.nanoTime()
        queue.put(Right(None))
      catch case e: Throwable => queue.put(Left(e))
    }
    private var finished = false

    def next(): Option[String] =
      if finished then None
      else queue.take() match
        case Right(piece @ Some(_)) => piece
        case Right(None) => finished = true; None
        case Left(e) => finished = true; throw e

    def text: String = whole
    def byStop: Boolean = stopped
    def timing: Timing =
      val first = if firstAt == 0L then endAt else firstAt
      Timing(tokens.length, math.max(first - began, 1L), made, math.max(endAt - first, 1L), reused)
    def close(): Unit = worker.get()

object WeftBackend:
  /** okay-llm's sampling as Weft's: a missing field is the default (temperature 0 is greedy), a missing seed drawn
   * once; the presence and frequency penalties cross as they are (0 is none) */
  def sampling(s: okay.llm.Sampling): weft.models.Sampling =
    weft.models.Sampling(s.temperature.getOrElse(0.0).toFloat, s.topK.getOrElse(0), s.topP.getOrElse(1.0).toFloat,
      s.seed.map(_.toInt).getOrElse(scala.util.Random.nextInt(1 << 20)),
      s.presencePenalty.getOrElse(0.0).toFloat, s.frequencyPenalty.getOrElse(0.0).toFloat)

  /** the model in `dir`, loaded on the backend's own MLX thread */
  /** requests that run TOGETHER (SPEC §16): `WEFT_BATCH=1` (a model with no adapter), every family but Qwen4 (its batched
   * step is not yet measured on the real model); `WEFT_BATCH=all` includes it */
  def batching(name: String): Boolean = sys.env.get("WEFT_BATCH") match
    case Some("1") => !name.toLowerCase.contains("qwen4")
    case Some("all") => true
    case _ => false

  def open(name: String, dir: Path): WeftBackend =
    WeftBackend(() => if batching(name) then BatchEngine(name, dir) else Engine(name, dir))

  /** a model by its name as `weft serve` takes it: `<repo>`, `<repo>+<adapter>`, `local/<name>` (resolved to a directory, an
   * adapter found as okay-mlx keeps them) */
  def named(name: String): WeftBackend =
    val (repo, adapter) = weft.app.Main.withAdapter(name)
    WeftBackend(() =>
      if batching(name) && adapter.isEmpty then BatchEngine(name, weft.app.Main.resolve(repo))
      else Engine(name, weft.app.Main.resolve(repo), adapter))
