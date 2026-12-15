package weft.graph

import okay.scala3.*

/** WRITE: a model writes the source of a subsystem's program for a step (SPEC §17.8). The other half of a `Written`
 * language: the model is asked here, the machine runs the source through `Exact`, and the loop between them — write,
 * run, a refusal told back, write again — is a program of the engine, so a handler around it sees every request (a
 * journal, a cache, a count of tokens). A batch: the sources of a level's nodes are asked at once, so a host can run
 * them as one. */
enum Write[X]:
  case Ask(requests: Vector[Write.Request]) extends Write[Vector[Write.Reply]]

object Write:
  /** what is asked: the writer's instructions, the step, the variables that are defined (name, shown value), the
   * value's kind, what the earlier tries said (the source and why it was refused), and the language's name (a grammar
   * the endpoint may decode under) */
  final case class Request(system: String, step: String, variables: Vector[(String, String)], expect: String,
      history: String, budget: Int, lang: String = "")
  final case class Reply(text: String, tokens: Int)

  def ask[R[_]](rs: Vector[Request])(using In[Write, R]): Vector[Reply] ! R = perform[Write](Ask(rs))
  trait Host:
    def ask(rs: Vector[Request]): Vector[Reply]
  def handler[R[_], Rest[_], A](h: Host)(p: A ! R)(using Split[Write, R, Rest]): A ! Rest =
    handle(p, Handler.tail[Write, Rest, A, A](a => pure(a))([X] => (op: Write[X]) => op match
      case Ask(rs) => h.ask(rs)))
  /** no writer: a plan with a written node fails at it */
  val none: Host = _ => throw new IllegalStateException("no model to write sources: the plan has a written node")

/** THE WRITE-RUN-REPAIR LOOP, as a program: each pending node asks for a source (all at once), the sources run through
 * `Exact`, and a refusal (or a value that is not the node's kind) is told back, twice at most */
object Written:
  private final case class Pending(job: Job, name: String, system: String, history: String, left: Int, tokens: Int, log: String)

  def solve[R[_]](jobs: Vector[Job], langs: Vector[Language])(using In[Write, R], In[Exact, R]): Vector[Result] ! R =
    val pending = jobs.flatMap { j => j.node.how match
      case How.Tool(name) => langs.find(_.name == name).map(_.writing).collect {
        case Writing.Written(system) => Pending(j, name, system, "", 2, 0, "") }
      case _ => None }
    round[R](pending, Vector.empty)

  private def expected(s: Schema): String = s match
    case Schema.Number(_) => "a number"
    case Schema.Choice(os) => "one of " + os.mkString(", ")
    case Schema.Text => "a short text"

  private def round[R[_]](pending: Vector[Pending], done: Vector[Result])(using In[Write, R], In[Exact, R]): Vector[Result] ! R =
    if pending.isEmpty then pure(done)
    else
      val asks = pending.map(p => Write.Request(p.system, p.job.node.goal,
        Bridge.inputs(p.job).toVector.map((k, v) => k -> Datum.show(v)), expected(p.job.node.schema), p.history,
        math.max(p.job.node.budget, 1500), p.name))
      Write.ask[R](asks).flatMap { replies =>
        pending.zip(replies).foldLeft(pure((Vector.empty[Pending], Vector.empty[Result])): (Vector[Pending], Vector[Result]) ! R) {
          (acc, pr) => acc.flatMap { (again, fin) =>
            val (p, rep) = pr
            val n = p.job.node
            val code = codeOf(rep.text)
            val tokens = p.tokens + rep.tokens
            (if isLiteral(code) then pure(Left[Refusal, Answer](Refusal.Syntax(
              "the answer is a literal you wrote, not a result the program computed: compute it from the given numbers with " +
                "code (loops, arithmetic)")))
            else Exact.run[R](Request(p.name, code, Bridge.inputs(p.job), Budget()))).map {
              case Right(a) =>
                val value = Bridge.value(a.value, n.schema)
                val log = p.log + s"--- source\n$code\n--- value ${Datum.show(a.value)} (${a.steps} steps, ${a.millis} ms, ${a.device})\n"
                if value == Value.Absent && p.left > 0 then
                  (again :+ p.copy(history = p.history + s"\nYour source:\n$code\ngave ${Datum.show(a.value)}, which is not ${n.schema}. Fix it.",
                    left = p.left - 1, tokens = tokens, log = log), fin)
                else (again, fin :+ Result(n.id, if value == Value.Absent then Status.Failed else Status.Proved, value, Nil, tokens, log))
              case Left(r) =>
                val log = p.log + s"--- source\n$code\n--- refused ${r.message}\n"
                if p.left > 0 then
                  (again :+ p.copy(history = p.history + s"\nYour source:\n$code\nwas refused: ${r.message}. Write a corrected one.",
                    left = p.left - 1, tokens = tokens, log = log), fin)
                else (again, fin :+ Result(n.id, Status.Failed, Value.Absent, Nil, tokens, log)) } } }
          .flatMap((again, fin) => round[R](again, done ++ fin)) }

  /** a program that is only `answer = <a literal>`: the model guessed in its head and wrote the guess (a hash table's
   * last index "7" where the table says 8, a limiting reagent not found: 115.8 for 46.2) - not computed, so not run */
  def isLiteral(code: String): Boolean =
    code.trim.matches("(?s)answer\\s*=\\s*(\"[^\"\\n]*\"|'[^'\\n]*'|-?[0-9][0-9_.eE+-]*)\\s*")

  /** the source in a model's reply: the first fenced block, else the whole text */
  def codeOf(text: String): String =
    val i = text.indexOf("```")
    if i < 0 then text.trim
    else
      val rest = text.substring(i + 3)
      val body = rest.dropWhile(_ != '\n').drop(1)
      val end = body.indexOf("```")
      (if end < 0 then body else body.substring(0, end)).trim
