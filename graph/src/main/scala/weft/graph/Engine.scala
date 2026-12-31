package weft.graph

import okay.scala3.*

/** a node ready to run: its inputs are the results of its dependencies, `known` every result computed so far in the
 * plan's order (so an executor sees its neighbours too, not only what it rests on), `attempt` counts retries */
final case class Job(node: Node, inputs: Map[Id, Result], attempt: Int, known: Vector[Result] = Vector.empty)

/** EXEC: what does the work. A level of nodes at once, so a handler can run them as one batch (§16); the answers are in
 * the jobs' order. A handler: a local model, a remote one, a tool, a script (tests). */
enum Exec[X]:
  case Run(jobs: Vector[Job]) extends Exec[Vector[Result]]

/** STORE: results and the traces kept beside them. `Recall` is the orchestrator's way to doubt a summary. */
enum Store[X]:
  case Put(result: Result) extends Store[Unit]
  case Recall(id: Id) extends Store[Option[String]]

/** PLANNER: the orchestrator's words after a level: the plan as it should go on, given the results so far (the same
 * plan when it has nothing to add) */
enum Planner[X]:
  case Extend(plan: Plan, results: Map[Id, Result]) extends Planner[Plan]

object Exec:
  def run[R[_]](jobs: Vector[Job])(using In[Exec, R]): Vector[Result] ! R = perform[Exec](Run(jobs))
  trait Host:
    def run(jobs: Vector[Job]): Vector[Result]
  def handler[R[_], Rest[_], A](h: Host)(p: A ! R)(using Split[Exec, R, Rest]): A ! Rest =
    handle(p, Handler.tail[Exec, Rest, A, A](a => pure(a))([X] => (op: Exec[X]) => op match
      case Run(jobs) => h.run(jobs)))

object Store:
  def put[R[_]](r: Result)(using In[Store, R]): Unit ! R = perform[Store](Put(r))
  def recall[R[_]](id: Id)(using In[Store, R]): Option[String] ! R = perform[Store](Recall(id))
  trait Host:
    def put(r: Result): Unit
    def recall(id: Id): Option[String]
  def handler[R[_], Rest[_], A](h: Host)(p: A ! R)(using Split[Store, R, Rest]): A ! Rest =
    handle(p, Handler.tail[Store, Rest, A, A](a => pure(a))([X] => (op: Store[X]) => op match
      case Put(r) => h.put(r)
      case Recall(id) => h.recall(id)))

  /** results and traces in memory */
  final class Memory extends Host:
    val results = scala.collection.mutable.LinkedHashMap.empty[Id, Result]
    def put(r: Result): Unit = results(r.id) = r
    def recall(id: Id): Option[String] = results.get(id).map(_.trace)

object Planner:
  def extend[R[_]](plan: Plan, results: Map[Id, Result])(using In[Planner, R]): Plan ! R =
    perform[Planner](Extend(plan, results))
  trait Host:
    def extend(plan: Plan, results: Map[Id, Result]): Plan
  def handler[R[_], Rest[_], A](h: Host)(p: A ! R)(using Split[Planner, R, Rest]): A ! Rest =
    handle(p, Handler.tail[Planner, Rest, A, A](a => pure(a))([X] => (op: Planner[X]) => op match
      case Extend(plan, results) => h.extend(plan, results)))
  /** a plan that never changes after it is made */
  val fixed: Host = (plan, _) => plan

/** how a run ended */
enum Ending:
  case Answered
  case NoAnswer
  case Rejected(why: List[Violation])
  case OutOfTokens
  case OutOfRounds

final case class Outcome(plan: Plan, results: Map[Id, Result], ending: Ending, spent: Int, rounds: Int,
    extensions: Int, refusedExtensions: List[List[Violation]]):
  /** the answer: the Answer node's result, when it is Proved */
  def answer: Option[Result] =
    plan.nodes.collect { case n if n.kind == Kind.Answer => results.get(n.id) }.flatten.find(_.status == Status.Proved)

/** THE ENGINE (SPEC §17.4): a plan is checked, then run a level at a time — the nodes whose dependencies are done, one
 * `Exec.Run`; a result that does not fit its node's schema is retried, then Failed; a node whose dependency Failed does
 * not run; each result is stored; after a level the orchestrator may extend the plan (an extension the rules refuse is
 * dropped and counted); it ends with an answer, or when nothing is left to run, or out of tokens or rounds. */
object Engine:
  def run[R[_]](plan0: Plan, limits: Limits = Limits())(using In[Exec, R], In[Write, R], In[Exact, R], In[Store, R], In[Planner, R]): Outcome ! R =
    val first = plan0.check(limits)
    if first.nonEmpty then pure(Outcome(plan0, Map.empty, Ending.Rejected(first), 0, 0, 0, Nil))
    else loop[R](plan0, limits, Map.empty, 0, 0, 0, Nil)

  private def failed(n: Node, why: String): Result = Result(n.id, Status.Failed, Value.Absent, Nil, 0, why)

  /** AN ANSWER NODE IS ASSEMBLY: a Failed one with a Proved dependency answers with that value instead (the last proved
   * dependency, coerced to its schema; the trace says so) - a run does not lose a proved result to its last step */
  private def rescue(plan: Plan, done: Map[Id, Result]): Vector[Result] =
    plan.nodes.filter(_.kind == Kind.Answer).flatMap { n =>
      done.get(n.id).filter(_.status == Status.Failed).flatMap { r =>
        n.deps.reverseIterator.flatMap(done.get).find(_.status == Status.Proved).map { d =>
          r.copy(status = Status.Proved, value = n.schema.coerce(d.value),
            trace = s"${r.trace}; took the value of ${d.id}: ${Value.text(d.value)}") } } }

  private def loop[R[_]](plan: Plan, limits: Limits, done: Map[Id, Result], spent: Int, rounds: Int, ext: Int,
      refused: List[List[Violation]])(using In[Exec, R], In[Write, R], In[Exact, R], In[Store, R], In[Planner, R]): Outcome ! R =
    def end(e: Ending) = pure[Outcome, R](Outcome(plan, done, e, spent, rounds, ext, refused))
    val waiting = plan.nodes.filterNot(n => done.contains(n.id))
    // a node whose dependency Failed does not run: it Failed too
    val (blocked, runnable) = waiting.partition(n => n.deps.forall(done.contains) && n.deps.exists(d => done(d).status == Status.Failed))
    val skipped = blocked.map(n => failed(n, "a dependency failed"))
    val ready = runnable.filter(_.deps.forall(done.contains))
    if skipped.nonEmpty then
      skipped.foldLeft(pure(()): Unit ! R)((acc, r) => acc.flatMap(_ => Store.put[R](r)))
        .flatMap(_ => loop[R](plan, limits, done ++ skipped.map(r => r.id -> r), spent, rounds, ext, refused))
    else if ready.isEmpty then
      if done.nonEmpty && Outcome(plan, done, Ending.NoAnswer, spent, rounds, ext, refused).answer.isDefined then end(Ending.Answered)
      else end(Ending.NoAnswer)
    else if rounds >= limits.rounds then end(Ending.OutOfRounds)
    else
      val known = plan.nodes.flatMap(n => done.get(n.id))
      attempt[R](ready.map(n => Job(n, n.deps.map(d => d -> done(d)).toMap, 0, known)), limits).flatMap { ran =>
        val cost = ran.map(_.tokens).sum
        val done2 = done ++ ran.map(r => r.id -> r)
        val saved = rescue(plan, done2)
        val done3 = done2 ++ saved.map(r => r.id -> r)
        (ran ++ saved).foldLeft(pure(()): Unit ! R)((acc, r) => acc.flatMap(_ => Store.put[R](r))).flatMap { _ =>
          val spent2 = spent + cost
          if spent2 > limits.tokens then pure(Outcome(plan, done3, Ending.OutOfTokens, spent2, rounds + 1, ext, refused))
          else if Outcome(plan, done3, Ending.Answered, spent2, rounds + 1, ext, refused).answer.isDefined then
            pure(Outcome(plan, done3, Ending.Answered, spent2, rounds + 1, ext, refused))
          else Planner.extend[R](plan, done3).flatMap { next =>
            if next == plan then loop[R](plan, limits, done3, spent2, rounds + 1, ext, refused)
            else
              val v = next.check(limits.copy(minLevels = 1))
              // a node already run stays, unless it FAILED: a repair replaces it and rewires what rested on it
              val kept = done3.forall((id, r) => r.status == Status.Failed || next.byId.contains(id))
              if v.isEmpty && kept then
                loop[R](next, limits, done3, spent2, rounds + 1, ext + 1, refused)
              else loop[R](plan, limits, done3, spent2, rounds + 1, ext, refused :+ (if v.isEmpty then List(Violation.Unknown(Id("(extension)"), Id("(a node already run was dropped)"))) else v)) } } }

  /** A LEVEL'S JOBS, each where it belongs: a node whose subsystem takes its goal as the source (calc) is answered here,
   * by `Exact.Run` — an operation of the program, so a handler around the engine sees every one (audit, a budget, a
   * cache, a journal); the others go to `Exec` in one batch, as before. The results are in the jobs' order. */
  def level[R[_]](jobs: Vector[Job])(using In[Exec, R], In[Write, R], In[Exact, R]): Vector[Result] ! R =
    Exact.systems[R].flatMap { langs =>
      val direct = langs.filter(l => l.writing == Writing.Direct || l.writing == Writing.Words).map(_.name).toSet
      val written = langs.filter(_.writing.isInstanceOf[Writing.Written]).map(_.name).toSet
      def isDirect(j: Job) = j.node.how match { case How.Tool(n) => direct(n); case _ => false }
      def isWritten(j: Job) = j.node.how match { case How.Tool(n) => written(n); case _ => false }
      val (mine, rest) = jobs.partition(isDirect)
      val (writing, others) = rest.partition(isWritten)
      val viaExec: Vector[Result] ! R = if others.isEmpty then pure(Vector.empty) else Exec.run[R](others)
      mine.foldLeft(pure(Vector.empty[Result]): Vector[Result] ! R)((acc, j) => acc.flatMap(rs => solve[R](j).map(rs :+ _)))
        .flatMap(solved => Written.solve[R](writing, langs).flatMap(wrote => viaExec.map(ran =>
          (solved ++ wrote ++ ran).sortBy(r => jobs.indexWhere(_.node.id == r.id))))) }

  /** one calc-like node: its goal is the source, its dependencies' values the inputs */
  private def solve[R[_]](j: Job)(using In[Exact, R]): Result ! R =
    val n = j.node
    val name = n.how match { case How.Tool(t) => t; case _ => "" }
    Exact.run[R](Request(name, n.goal, Bridge.inputs(j))).map {
      case Right(a) =>
        Result(n.id, Status.Proved, Bridge.value(a.value, n.schema), Nil, 0,
          s"${n.goal} = ${Datum.show(a.value)}" + (if a.output.isEmpty then "" else s"\n${a.output}"))
      case Left(r) => Result(n.id, Status.Failed, Value.Absent, Nil, 0, r.message) }

  /** a level's jobs run; those whose result does not fit its schema run again (up to `retries`), then Failed */
  private def attempt[R[_]](jobs: Vector[Job], limits: Limits)(using In[Exec, R], In[Write, R], In[Exact, R]): Vector[Result] ! R =
    level[R](jobs).flatMap { got =>
      val checked = jobs.zip(got).map((j, r) => (j, r, r.id == j.node.id && (r.status == Status.Failed || j.node.schema.accepts(r.value))))
      val bad = checked.filter(!_._3).map(_._1)
      val retry = bad.filter(_.attempt < limits.retries).map(j => j.copy(attempt = j.attempt + 1))
      val gaveUp = bad.filterNot(_.attempt < limits.retries)
      val ok = checked.filter(_._3).map(_._2)
      val again: Vector[Result] ! R = if retry.isEmpty then pure(Vector.empty) else attempt[R](retry, limits)
      again.map { more =>
        val failedNow = gaveUp.map(j => failed(j.node, "the result does not fit the node's schema"))
        // the order of the jobs
        (ok ++ more ++ failedNow).sortBy(r => jobs.indexWhere(_.node.id == r.id))
      } }
