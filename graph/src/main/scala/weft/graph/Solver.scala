package weft.graph

import scala.util.chaining.*

import okay.effects.json.Json

import java.nio.file.{Files, Path}

/** A MODEL THAT CHOOSES ITS OWN WAY (SPEC §17.13). A plan fixed in advance by a planner that has not yet seen the problem
 * worked, loses to one long chain of thought where the problem is read and a formula chosen (RESULTS.md). The
 * monolith's strength is one flow that keeps what it learned; its weakness is a context that only grows. Here ONE
 * controller model keeps a SHORT context — the problem and a few lines of notes, one per step — and each step it chooses
 * the instrument:
 *   think   a full chain of thought on a focused question (no "be brief": the model reasons as far as it needs); only a
 *           conclusion and one line of why come back, the whole reasoning goes to the trace;
 *   compute a program the model writes and a machine runs, exact: counting, iteration, search, number theory;
 *   book    a question the laws of a book answer, joined and computed by a machine, if this run has one (§17.14);
 *   verify  a claim re-derived from scratch by a DIFFERENT method, compared exactly with the claim;
 *   plan    the orchestrator's decomposition, for a problem of many independent parts;
 *   answer  done.
 * It may change its mind: a result that disagrees with another is a reason for a third route, not for the same one
 * again. The engine, not the model's trust, bounds it: a step cap and a token cap, and an answer no instrument backed is
 * said so. The choices are data (the notes), so a run teaches (Distill) the next controller which instrument fits which
 * problem. */
object Solver:
  val system: String =
    """You solve a problem by choosing, step by step, an INSTRUMENT. You keep a short list of notes; you never carry a long
      |reasoning yourself. Each turn reply with ONE JSON object and nothing else:
      |  {"do":"think","goal":"<a focused question; one chain of thought answers it>"}
      |  {"do":"compute","goal":"<WHAT to compute, in words; a program is written and RUN by a machine>"}
      |  {"do":"verify","claim":"<the answer so far>"}   (re-derived from scratch by a different method and compared)
      |  {"do":"plan","goal":"<the problem, when it has several independent parts>"}
      |  {"do":"answer","value":"<the final answer, the value only>"}
      |Choose by the kind of work:
      |- reading a situation, choosing a formula, a derivation, a unit conversion: think (one question, the whole problem is
      |  fine for a short one).
      |- counting cases, simulating a loop or a process, number theory, modular arithmetic, exhaustive search, bit/address
      |  arithmetic: compute. A machine does these exactly; a model reasoning in its head does not.
      |- a compute goal says WHAT is asked, never the formula, the method or code: the programmers read the problem and choose their
      |  own approach (a formula you dictate is copied, slip and all, by all three).
      |- compute runs THREE independent programs and tells how many agree. Agreement with an earlier think answer is solid. If a
      |  compute and a think DIFFER, one slipped: compute again with the question only (no method), then answer what the machine
      |  programs agree on; if they still agree with the first compute, answer it.
      |- after a result: if you are not sure of it, or two notes differ, get an independent result with a DIFFERENT instrument
      |  (a think answer is checked by compute, a compute answer by think), then decide. Do not repeat the same instrument on
      |  the same question hoping for another answer.
      |- when a note shows you were wrong, say so by your next step: change the question or the instrument.
      |- answer as soon as the result is solid: two routes agree, or one exact computation. A think and a verify are both a
      |  model reasoning: for counting, a simulation, number theory or an exhaustive search they can agree and both be wrong (a
      |  slip in the same formula), so there at least one route must be a compute. Do not spend steps for nothing.
      |- a rounding the problem allows is a tolerance, not a target: answer with the computed value as it stands (at least 4
      |  significant digits), never rounded harder than the problem says (15.517 stays 15.517, not 16). Copy a note's value digit for digit,
      |  the decimal point included (a note that says 0.49 is answered 0.49, not 49), unless the problem asks another unit.
      |Answer with the value alone (a number, or the word asked for).""".stripMargin

  /** the same with a book to ask: its line among the instruments, and when to choose it */
  def systemWith(book: Option[Subsystem]): String = book.fold(system) { b =>
    val verify = "  {\"do\":\"verify\""
    val choose = "Choose by the kind of work:\n"
    system
      .replace(verify, s"  {\"do\":\"book\",\"goal\":\"<one quantity asked of a book, in words>\"}   (${b.language.use})\n$verify")
      .replace(choose, choose + "- a quantity of a situation the books speak of (see what each is about): book, as the FIRST step, " +
        "before you think of a formula\n  or write a program. Ask it the whole situation in the problem's own words, with " +
        "every number, adding nothing\n  the problem does not say; no formula. What it " +
        "tells is computed by a\n  machine and is as solid as a compute, if what it took to be so fits the problem; look at that, and " +
        "at the unit. If it does not\n  tell, do not ask it the same again: think or compute.\n") }

  private val thinkerSystem = "You are a careful solver. Reason step by step as far as the question needs, check your arithmetic, " +
    "then end with two lines: 'Why: <one sentence: the method>' and 'Answer: <the value only>'. Do not round the answer: even when the problem says a rounding is enough, give at least 4 significant digits."

  final case class Note(step: Int, instrument: String, ask: String, value: Value, why: String, agree: Int = 0)

  /** the controller's reply as an action, or why it is not one */
  def action(text: String): Either[String, Json] =
    val i = text.indexOf('{'); val j = text.lastIndexOf('}')
    if i < 0 || j < i then Left("no JSON object") else
      try
        val o = Json.fromText(text.substring(i, j + 1))
        o.field("do").collect { case Json.Str(s) if Set("think", "compute", "book", "verify", "plan", "answer")(s) => o }
          .toRight("do is think, compute, book, verify, plan or answer")
      catch case e: Exception => Left(s"not JSON: ${e.getMessage.take(80)}")

  private def str(o: Json, k: String): String = o.field(k).collect { case Json.Str(s) => s; case Json.Num(n) => n.toString }.getOrElse("")

  def notes(ns: Vector[Note]): String =
    if ns.isEmpty then "(none yet)"
    else ns.map(n => s"[${n.step}] ${n.instrument}: ${n.ask.take(160)} -> ${Hybrid.text(n.value).take(120)}" +
      (if n.why.nonEmpty then s" (${n.why.take(if n.instrument == "book" then 700 else 160)})" else "")).mkString("\n")

  /** the instruments whose value a machine computed */
  private val exactly = Set("compute", "book")

  final case class Run(answer: String, steps: Vector[Note], tokens: Int, ending: String)

  /** no answer chosen: the value the machine's programs agreed on most (the most witnesses, a tie to the earliest), else what the notes agree on */
  def fallback(ns: Vector[Note]): String =
    val exact = ns.filter(n => exactly(n.instrument) && n.value != Value.Absent)
    // a value counts every program that wrote it, in every compute (the same value from two computes is two witnesses); a tie goes
    // to the EARLIEST (a later compute was asked with the first's answer in its question: it is not independent)
    if exact.nonEmpty then
      val byValue = exact.groupBy(n => Hybrid.canon(n.value))
      val best = byValue.values.maxBy(g => (g.map(_.agree).sum, -g.map(_.step).min))
      Hybrid.text(best.minBy(_.step).value)
    else Hybrid.decide(ns.reverse.map(n => n.instrument -> n.value).toList).answer

  /** a reasoning's number that is only a ROUNDING of a number a machine computed (16 for 15.517: the thinker rounds as the
   * problem allows) is the machine's number: it is not a second opinion, and it must not outvote the exact value */
  def unrounded(v: Value, ns: Vector[Note]): Value =
    val t = Hybrid.text(v).trim.replace(",", "")
    val num = """-?\d+(?:\.\d+)?""".r
    if !num.matches(t) then v
    else
      val x = t.toDouble
      val half = 0.5 * math.pow(10, -t.indexOf('.').pipe(i => if i < 0 then 0 else t.length - i - 1))
      ns.reverse.iterator.filter(n => exactly(n.instrument)).map(_.value).filter(_ != Value.Absent)
        .find(c => Hybrid.text(c).trim.toDoubleOption.exists(y => y != x && math.abs(y - x) <= half + 1e-12))
        .getOrElse(v)

  /** the numbers of a problem that a question made of it does not have */
  private[graph] def leftOut(problem: String, question: String): Vector[String] =
    def numbers(s: String) = "\\d+(?:[.,]\\d+)?".r.findAllIn(s).toVector.map(_.replace(',', '.')).distinct
    numbers(problem).filterNot(numbers(question).toSet)

  /** one problem: the controller picks instruments until it answers or the caps are met */
  def solve(controller: Chat, thinker: Chat, coder: Chat, planner: Chat, asked: String, maxSteps: Int = 8, tokenCap: Int = 30000,
      book: Option[Subsystem] = Exact.standard(BookSystem.name)): Run =
    // every role reads the problem without the rounding it allows ("2 significant digits are enough"): a 4B controller
    // that sees it answers 16 for the exact 15.517 the machine computed
    val problem = RemoteExec.unallowed(asked)
    val rules = systemWith(book)
    var ns = Vector.empty[Note]; var tokens = 0; var step = 0
    var told = ""
    var pushed = false
    var reminded = false
    var result: Option[Run] = None
    val writers = Vector(coder, coder.at(0.5), coder.at(0.8)).map(new RemoteExec(_, problem))
    val planned = new RemoteExec(thinker, problem)
    def finish(a: String, how: String) = result = Some(Run(a, ns, tokens, how))
    while result.isEmpty do
      step += 1
      if step > maxSteps || tokens > tokenCap then
        // no answer chosen: what the notes agree on, else the last value
        finish(fallback(ns), if step > maxSteps then "out of steps" else "out of tokens")
      else
        val (reply, t) = controller.ask(rules, s"Problem:\n$problem\n\nNotes so far:\n${notes(ns)}\n$told\nYour next step:", 400)
        tokens += t; told = ""
        action(reply) match
          case Left(why) => told = s"\n(Your last reply was not an action: $why. Reply with one JSON object.)\n"
          case Right(o) => str(o, "do") match
            case "answer" =>
              val v = str(o, "value")
              // a number no machine has computed is one model's reasoning (two of them can agree and both slip): once, the
              // controller is told to run a compute before it answers
              if !pushed && v.trim.toDoubleOption.isDefined && !ns.exists(n => exactly(n.instrument) && n.value != Value.Absent)
                  && !ns.exists(_.instrument == "compute") then
                pushed = true
                told = "\n(No compute has run: a number from reasoning alone can be wrong even when two reasonings agree. Run a compute for it, then answer.)\n"
              else finish(v, if ns.nonEmpty then "answered" else "answered unaided")
            case kind @ ("think" | "verify") =>
              val goal = if kind == "think" then str(o, "goal")
                else s"Solve the problem from scratch by a DIFFERENT method than the claim `${str(o, "claim")}` came from, and say what you get."
              val ctx = s"Problem:\n$problem\n\n" + (if kind == "think" && ns.nonEmpty then s"Known so far:\n${notes(ns)}\n\n" else "") + s"Question: $goal"
              val (text, tk) = thinker.ask(thinkerSystem, ctx, 3500)
              tokens += tk
              val why = text.linesIterator.toList.reverse.find(_.trim.toLowerCase.startsWith("why:")).map(_.trim.drop(4).trim).getOrElse("")
              val v = unrounded(RemoteExec.read(text, Schema.Text), ns)
              val agreed = if kind == "verify" then
                if Hybrid.canon(v) == Hybrid.canon(Value.Str(str(o, "claim"))) then "agrees with the claim" else "DIFFERS from the claim"
              else ""
              ns = ns :+ Note(step, kind, goal, v, (agreed + " " + why).trim)
            case "book" if !reminded && leftOut(problem, str(o, "goal")).nonEmpty =>
              reminded = true
              // said over in its own words, a well 4 J deep became an endless one, and the book answered that question
              told = s"\n(The book was not asked yet: your question leaves out what the problem tells with the " +
                s"number ${leftOut(problem, str(o, "goal")).mkString(", ")}. Ask again in the problem's own words: with it, if it " +
                "belongs to this quantity; without it, if it does not. Add nothing the problem does not say.)\n"
            case "book" =>
              val goal = str(o, "goal")
              val told = book.fold[Either[Refusal, Answer]](Left(Refusal.Unsupported("there is no book here")))(b =>
                b.run(Request(b.language.name, goal)))
              ns = ns :+ told.fold(why => Note(step, "book", goal, Value.Absent, why.message),
                a => Note(step, "book", goal, Value.of(a.value), a.output.replace('\n', ' '), 1))
            case "compute" =>
              // THREE PROGRAMS, written independently (the first greedy, two drawn), RUN by a machine, their values voted: the
              // machine is exact, the program is the model's, and one program is one chance for a slip
              val goal = str(o, "goal")
              def write(ws: Vector[RemoteExec], tag: String): Vector[Result] =
                ws.indices.map { i =>
                  val node = Node(Id(s"s${step}$tag$i"), Kind.Derive, goal, Nil, Schema.Text, 1500, How.Tool("prog"))
                  var out: Option[Result] = None
                  val th = Thread(new Runnable { def run(): Unit =
                    out = Some(try weft.graph.Run.level(Vector(Job(node, Map.empty, 0)), ws(i)).head
                      catch case e: Exception => Result(node.id, Status.Failed, Value.Absent, Nil, 0, s"error: ${e.getMessage}")) })
                  th.start(); (th, () => out.get) }.map((th, get) => { th.join(); get() }).toVector
              // ONE LEVEL of k programs for the goal through one writer: its requests are the same, so they go as one request
              // for k answers (`Chat.askMany`) and the gateway runs them side by side
              def level(w: RemoteExec, k: Int, tag: String): Vector[Result] =
                val jobs = (0 until k).toVector.map(i =>
                  Job(Node(Id(s"s${step}$tag$i"), Kind.Derive, goal, Nil, Schema.Text, 1500, How.Tool("prog")), Map.empty, 0))
                try weft.graph.Run.level(jobs, w)
                catch case e: Exception =>
                  jobs.map(j => Result(j.node.id, Status.Failed, Value.Absent, Nil, 0, s"error: ${e.getMessage}"))
              // `ORCH_WRITERS=3`: the three at once (greedy, two drawn), as before; by default two drawn programs first, in one
              // request, and a third (the greedy one) only when the two do not agree: at most 2 sequences at the gateway at a time
              val threeAtOnce = sys.env.get("ORCH_WRITERS").contains("3")
              val first = if threeAtOnce then write(writers, "p") else level(writers(1), 2, "p")
              // the small writer could not agree on a program (every one failed, or no two gave the same value): the thinker, a
              // model that can write the harder ones (a dynamic program), writes two more, and all the values are voted
              def agreeing(rs: Vector[Result]) = rs.filter(r => r.status != Status.Failed && r.value != Value.Absent)
                .groupBy(r => Hybrid.canon(r.value)).values.map(_.size).maxOption.getOrElse(0)
              val second = if threeAtOnce || agreeing(first) >= 2 then first else first ++ level(writers(0), 1, "q")
              val rs = if agreeing(second) >= 2 || coder.model == thinker.model then second
                else if threeAtOnce then
                  second ++ write(Vector(new RemoteExec(thinker, problem), new RemoteExec(thinker.at(0.5), problem)), "t")
                else second ++ level(new RemoteExec(thinker.at(0.5), problem), 2, "t")
              tokens += rs.map(_.tokens).sum
              val ok = rs.filter(r => r.status != Status.Failed && r.value != Value.Absent)
              val groups = ok.groupBy(r => Hybrid.canon(r.value)).toList.sortBy(-_._2.size)
              groups.headOption match
                case Some((_, best)) =>
                  val others = groups.drop(1).map((c, v) => s"${v.size}x ${c.take(30)}").mkString(", ")
                  ns = ns :+ Note(step, "compute", goal, best.head.value,
                    s"${best.size} of ${rs.size} programs agree, run by a machine, exact" + (if others.nonEmpty then s"; the others: $others" else ""),
                    best.size)
                case None =>
                  ns = ns :+ Note(step, "compute", goal, Value.Absent, "all programs failed: " + rs.head.trace.takeRight(160))
            case "plan" =>
              val (p, pt) = try Planning.plan(planner, str(o, "goal").ifEmpty(problem)) catch case e: Exception => (Left(e.getMessage), 0)
              tokens += pt
              p match
                case Right(plan) =>
                  // after each level the planner may extend the plan; the extensions are counted with the tokens
                  val extender = new RemotePlanner(planner, problem)
                  val (out, _) = weft.graph.Run.execute(plan, planned, Planning.proof, extender)
                  tokens += out.spent + extender.spent
                  val why = "by decomposition" + (if out.extensions > 0 then s", ${out.extensions} extensions" else "")
                  ns = ns :+ Note(step, "plan", str(o, "goal"), out.answer.map(_.value).getOrElse(Value.Absent), why)
                case Left(why) => ns = ns :+ Note(step, "plan", str(o, "goal"), Value.Absent, s"no plan: ${why.take(100)}")
            case other => told = s"\n(unknown action $other)\n"
    result.get

  extension (s: String) private def ifEmpty(t: String): String = if s.trim.isEmpty then t else s

/** Roles may live on different models (a big one to think, a small batched one to steer and to write programs):
 * `ORCH_CODER="<endpoint> <model>"` writes the programs (default: the executor); `ORCH_CONTROLLER_*` are the first two
 * arguments. `ORCH_PAR=n` runs n tasks at once (a batching gateway steps them together). */
@main def agentic(controllerEndpoint: String, controllerModel: String, execEndpoint: String, execModel: String,
    tasksFile: String, out: String, limit: String = "1000"): Unit =
  // ORCH_SPAWN=1: a model that is not the thinker's runs on a gateway of its own, forked by the stable one (Fork)
  val controllerAt = if controllerModel == execModel then controllerEndpoint else Fork.lease(controllerEndpoint, controllerModel)
  val controller = new Chat(controllerAt, controllerModel)
  val planner = Chat.planner(controllerAt, controllerModel)
  val thinker = new Chat(execEndpoint, execModel)
  val coder0 = sys.env.get("ORCH_CODER").map(_.trim.split("\\s+")).filter(_.length == 2)
    .map(a => new Chat(if a(1) == controllerModel then controllerAt else if a(1) == execModel then execEndpoint
      else Fork.lease(a(0), a(1)), a(1))).getOrElse(thinker)
  // one gateway holds one big model: a coder on the controller's endpoint runs as the controller's model
  val coder = Chat.oneModel(controller, coder0.endpoint, coder0.model)
  val par = sys.env.get("ORCH_PAR").flatMap(_.toIntOption).filter(_ > 0).getOrElse(1)
  val tasks = Files.readAllLines(Path.of(tasksFile)).toArray.toList.map(_.toString).filter(_.trim.nonEmpty).take(limit.toInt).map { l =>
    val j = Json.fromText(l); (j("id").string, j("prompt").string) }
  val outPath = Path.of(out)
  val done = Run.done(outPath)
  def open(f: String) = Files.newBufferedWriter(Path.of(f), java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND)
  val w = open(out)
  val sft = sys.env.get("ORCH_SFT").map(open)
  val trace = sys.env.get("ORCH_TRACE").map(open)
  val answered = java.util.concurrent.atomic.AtomicInteger(0)
  val pool = java.util.concurrent.Executors.newFixedThreadPool(par)
  def work(id: String, problem: String, n: Int): Unit =
    val t0 = System.nanoTime()
    val seen = scala.collection.mutable.ArrayBuffer.empty[Json]
    def tap(role: String)(s: String, u: String, r: String): Unit = seen.synchronized {
      seen += Json.obj("role" -> Json.str(role), "system" -> Json.str(s), "user" -> Json.str(u), "reply" -> Json.str(r)) }
    val r = try Solver.solve(controller.tapped(tap("controller")), thinker.tapped(tap("thinker")), coder.tapped(tap("coder")),
        planner.tapped(tap("planner")), problem)
      catch case e: Exception => Solver.Run("", Vector.empty, 0, s"error: ${e.getMessage}")
    if r.answer.nonEmpty then answered.incrementAndGet()
    // a task that ended in an error (a service restarted under it, past the retries) is not recorded: the next run does it
    if !r.ending.startsWith("error") then outPath.synchronized {
      sft.foreach { sw => sw.write(Json.obj("id" -> Json.str(id), "exchanges" -> Json.Arr(seen.synchronized(seen.toVector))).render + "\n"); sw.flush() }
      trace.foreach { tw => tw.write(Json.obj("id" -> Json.str(id), "answer" -> Json.str(r.answer), "ending" -> Json.str(r.ending),
        "steps" -> Json.Arr(r.steps.map(s => Json.obj("step" -> Json.num(s.step), "instrument" -> Json.str(s.instrument),
          "ask" -> Json.str(s.ask), "value" -> Json.str(Hybrid.text(s.value)), "why" -> Json.str(s.why)))))
        .render + "\n"); tw.flush() }
      w.write(Json.obj("id" -> Json.str(id), "answer" -> Json.str(r.answer), "tokens" -> Json.num(r.tokens),
        "planner" -> Json.num(0), "executors" -> Json.num(r.tokens), "nodes" -> Json.num(r.steps.size),
        "ending" -> Json.str(r.ending)).render + "\n"); w.flush() }
    System.err.println(f"[${n + 1}/${tasks.size}] $id: ${r.answer} (${r.ending}, ${r.steps.map(_.instrument).mkString(">")}, ${r.tokens} tokens, ${(System.nanoTime() - t0) / 1e9}%.0f s)")
  val jobs = for ((id, problem), n) <- tasks.zipWithIndex if !done(id) yield pool.submit(new Runnable { def run(): Unit = work(id, problem, n) })
  jobs.foreach(_.get())
  pool.shutdown()
  Fork.releaseAll()
  w.close(); sft.foreach(_.close()); trace.foreach(_.close())
  System.err.println(s"done: ${answered.get} answered")
