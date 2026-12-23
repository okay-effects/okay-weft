package weft.graph.loop

import okay.effects.json.Json
import java.nio.file.{Files, Path}
import java.util.concurrent.ConcurrentHashMap

/** THE LOOP AS A TOOL (specs/loop.md §1–§8, for an agent's door): a task's prose in, the loop run on a gateway —
 * the model of the task, its validation, the hypotheses, the exact solver or the checks — and a short answer out: the
 * value, why, how many cycles and tokens, and where the trace is on disk. A run longer than the caller waits goes on
 * in its own thread; `state` reads it back by id. */
object LoopDoor:
  /** the gateway and model the loop asks: WEFT_LOOP_URL / WEFT_LOOP_MODEL, else the planner's */
  def endpoint: (String, String) =
    (sys.env.get("WEFT_LOOP_URL").orElse(sys.env.get("WEFT_PLANNER_URL")).getOrElse("http://127.0.0.1:8090"),
      sys.env.get("WEFT_LOOP_MODEL").orElse(sys.env.get("WEFT_PLANNER_MODEL"))
        .getOrElse("mlx-community/Qwen4-35B-A3B-oQ4e-mtp"))

  /** where the loop's runs are kept: WEFT_LOOP_DIR, else ~/.cache/weft/loops */
  def root: Path = sys.env.get("WEFT_LOOP_DIR").map(Path.of(_))
    .getOrElse(Path.of(sys.props("user.home"), ".cache", "weft", "loops"))

  private final case class Running(thread: Thread, host: ChatHost)
  private val running = new ConcurrentHashMap[String, Running]()
  private val started = java.util.concurrent.atomic.AtomicLong(0)

  /** start the loop on a task with a host; wait up to `waitMillis`; the run's state then */
  def solve(prose: String, waitMillis: Long, dir: Path = root, host: => ChatHost = {
    val (url, model) = endpoint; ChatHost(new weft.graph.Chat(url, model)) },
      classes: List[String] = Problem.classes,
      proved: Boolean = false): Json =
    val stamp = java.time.LocalDateTime.now().format(java.time.format.DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss"))
    // counted: by the clock alone two loops started at one instant were one run, and each could be told the other's
    // answer (a gateway's batch lets go of two requests at once)
    val id = s"$stamp-${System.nanoTime() % 100000}-${started.incrementAndGet()}"
    val h = host
    // the run's end is handed over as it is; the disk keeps the trace, and the end for who asks later by id
    val end = java.util.concurrent.atomic.AtomicReference[Option[String]](None)
    val disk = Store.disk(dir)
    val store = new Store:
      def write(path: String, text: String): Unit =
        disk.write(path, text)
        if path == s"$id/result.json" then end.set(Some(text))
      def read(path: String): Option[String] = disk.read(path)
    val work: Runnable = () =>
      try Loop.run(id, prose, h, store, classes = classes, proved = proved)
      catch case e: Exception =>
        store.write(s"$id/result.json", Json.obj("exit" -> Json.str(s"error: ${e.getMessage}"),
          "cycles" -> Json.num(0)).render)
      finally running.remove(id)
    val t = new Thread(work, s"loop-$id")
    running.put(id, Running(t, h))
    t.setDaemon(true); t.start(); t.join(waitMillis)
    end.get.fold(state(id, dir))(ended(id, _, dir.resolve(id)))

  /** a run's state: done with its answer (or why it exited), or running; the trace's directory either way */
  /** a run's state once it is no longer running, or as it stands after `waitMs`: one call of `loop_status` covers
   * minutes — polled a turn each, an agent spent its 8 turns on a 407 s loop and never answered */
  def follow(id: String, waitMs: Long, under: Path = root): Json =
    val until = System.currentTimeMillis() + waitMs
    var s = state(id, under)
    while s.field("state").exists(_.string == "running") && System.currentTimeMillis() < until do
      Thread.sleep(math.min(500L, math.max(1L, until - System.currentTimeMillis())))
      s = state(id, under)
    s

  /** what an agent is told to do with a refusal */
  val refusalSay: String = "The loop could not prove an answer. Tell the user that, with the reason in `exit`; do " +
    "not give an answer of your own in its place (a guess here was wrong)."

  def state(id: String, under: Path = root): Json =
    val dir = under.resolve(id)
    val result = dir.resolve("result.json")
    if Files.exists(result) then return ended(id, Files.readString(result), dir)
    val tokens = Option(running.get(id)).map(_.host.tokens.get)
    if Files.isDirectory(dir) || tokens.isDefined then
      val cycles = if Files.isDirectory(dir) then Files.list(dir).filter(_.getFileName.toString.startsWith("cycle-"))
        .count() else 0L
      Json.obj("run" -> Json.str(id), "state" -> Json.str("running"), "cycles" -> Json.num(cycles),
        "tokens" -> Json.num(tokens.getOrElse(0)), "trace" -> Json.str(dir.toString))
    else Json.obj("run" -> Json.str(id), "state" -> Json.str("unknown"))

  /** a run that ended, by its `result.json` */
  private def ended(id: String, result: String, dir: Path): Json =
    val r = Json.fromText(result)
    val fields = r match { case Json.Obj(fs) => fs.toVector; case _ => Vector.empty }
    val answered = r.field("answer").isDefined
    // a refusal says what to do with it, in the result the agent reads: given only `exit`, an agent guessed an
    // answer of its own after the loop could not prove one (okay-orchestra RESULTS "agent-door2", assignment)
    val say = if answered then Vector.empty else Vector("say" -> Json.str(LoopDoor.refusalSay))
    Json.obj((Vector("run" -> Json.str(id), "state" -> Json.str(if answered then "answered" else "exited")) ++
      fields ++ say ++ Vector("trace" -> Json.str(dir.toString)))*)
