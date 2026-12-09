package weft.graph

import okay.effects.json.Json

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.util.concurrent.CompletableFuture

/** A MODEL BEHIND AN OPENAI-COMPATIBLE ENDPOINT (okay-mlx, `weft serve`): a question, the reply and the tokens it cost.
 * A reasoning block (`</think>`) is cut from the reply, its tokens still counted. */
final class Chat(val endpoint: String, val model: String):
  private val http = HttpClient.newHttpClient()
  def ask(system: String, user: String, maxTokens: Int): (String, Int) =
    val body = Json.obj("model" -> Json.str(model), "temperature" -> Json.num(0), "max_tokens" -> Json.num(maxTokens),
      "messages" -> Json.arr(Json.obj("role" -> Json.str("system"), "content" -> Json.str(system)),
        Json.obj("role" -> Json.str("user"), "content" -> Json.str(user)))).render
    val resp = http.send(HttpRequest.newBuilder(URI.create(endpoint + "/v1/chat/completions"))
      .header("content-type", "application/json").POST(HttpRequest.BodyPublishers.ofString(body)).build(),
      HttpResponse.BodyHandlers.ofString()).body()
    val j = Json.fromText(resp)
    val text = j("choices").list.headOption.map(c => c("message")("content")).collect { case Json.Str(s) => s }.getOrElse("")
    val tokens = j("usage").field("completion_tokens").map(_.int).getOrElse(0)
    (text.split("</think>").last.trim, tokens)

/** THE EXECUTORS (SPEC §17.3 handler of `Exec`): a model node asks `chat` with the problem, the node's goal and the results
 * of its dependencies, and reads the answer by the node's schema; a `calc` node is computed; `vote` and `pick` are
 * functions over the dependencies' values. A level's model nodes run at once. */
final class RemoteExec(chat: Chat, problem: String) extends Exec.Host:
  private val system = "You are an executor: one small step of a larger plan. Do exactly the step asked, using the known " +
    "results given; be brief and careful. End with a line 'Answer: <value>' and nothing after it."

  def run(jobs: Vector[Job]): Vector[Result] =
    val fs = jobs.map(j => CompletableFuture.supplyAsync(() => one(j)))
    fs.map(_.join())

  private def nums(j: Job): Map[String, Double] =
    j.inputs.collect { case (id, Result(_, _, Value.Num(x), _, _, _)) => id.value -> x }

  private def one(j: Job): Result =
    val n = j.node
    n.how match
      case How.Tool(_) =>
        Calc.eval(n.goal, nums(j)) match
          case Right(x) => Result(n.id, Status.Proved, Value.Num(x), Nil, 0, s"${n.goal} = $x")
          case Left(e) => Result(n.id, Status.Failed, Value.Absent, Nil, 0, e)
      case How.Code("pick") =>
        val last = n.deps.lastOption.flatMap(j.inputs.get)
        last.fold(Result(n.id, Status.Failed, Value.Absent, Nil, 0, "no dependency"))(r =>
          Result(n.id, if r.status == Status.Failed then Status.Failed else Status.Proved, r.value, Nil, 0, s"picked ${r.id}"))
      case How.Code(_) =>
        val vs = n.deps.flatMap(j.inputs.get).filter(_.status != Status.Failed).map(_.value)
        val chosen = vote(vs.toVector)
        Result(n.id, if chosen == Value.Absent then Status.Failed else Status.Proved, chosen, Nil, 0, s"voted among ${vs.size}")
      case How.Model(_) =>
        val known = n.deps.flatMap(j.inputs.get).map(r => s"- ${r.id} = ${show(r.value)}").mkString("\n")
        val user = s"Problem:\n$problem\n\nYour step: ${n.goal}\n" + (if known.nonEmpty then s"\nKnown results:\n$known\n" else "") +
          s"\n${ask(n.schema)}"
        val (text, tokens) = chat.ask(system, user, n.budget)
        val value = read(text, n.schema)
        val status = (n.kind, value) match
          case (Kind.Check, Value.Str(s)) if s.equalsIgnoreCase("no") => Status.Refuted
          case (_, Value.Absent) => Status.Failed
          case _ => Status.Proved
        Result(n.id, status, if value == Value.Absent then Value.Str(text.takeRight(200)) else value, Nil, tokens, text)

  private def ask(s: Schema): String = s match
    case Schema.Number(u) => s"End with 'Answer: <a number${if u.nonEmpty then s" in $u" else ""}>'."
    case Schema.Choice(os) => s"End with 'Answer: <one of ${os.mkString(", ")}>'."
    case Schema.Text => "End with 'Answer: <your answer>'."

  private def show(v: Value): String = v match
    case Value.Num(x) => if x == x.toLong && math.abs(x) < 1e15 then x.toLong.toString else x.toString
    case Value.Str(s) => s
    case Value.Absent => "(none)"

  /** the value a reply gives by a schema; `Absent` when it gives none */
  def read(text: String, s: Schema): Value =
    val tail = text.linesIterator.toList.reverse.find(_.trim.toLowerCase.startsWith("answer:")).map(_.trim.drop(7).trim).getOrElse(text.trim)
    s match
      case Schema.Number(_) =>
        """-?\d+(?:\.\d+)?(?:[eE][-+]?\d+)?""".r.findAllIn(tail.replace(",", "")).toList.lastOption.flatMap(_.toDoubleOption).fold(Value.Absent: Value)(Value.Num(_))
      case Schema.Choice(os) => os.find(o => tail.toLowerCase.contains(o.toLowerCase)).fold(Value.Absent: Value)(Value.Str(_))
      case Schema.Text => if tail.isEmpty then Value.Absent else Value.Str(tail.stripPrefix("**").stripSuffix("**").trim)

  /** the majority among numbers equal to 3 digits (else the median), or among words */
  private def vote(vs: Vector[Value]): Value =
    val xs = vs.collect { case Value.Num(x) => x }
    if xs.nonEmpty then
      def same(a: Double, b: Double) = math.abs(a - b) <= 1e-3 * math.max(1.0, math.abs(a))
      val groups = xs.map(x => xs.filter(same(x, _))).maxBy(_.size)
      if groups.size * 2 > xs.size || groups.size > 1 then Value.Num(groups.head)
      else Value.Num(xs.sorted.apply(xs.size / 2))
    else
      val ss = vs.collect { case Value.Str(s) => s.trim.toLowerCase }
      if ss.isEmpty then Value.Absent else Value.Str(ss.groupBy(identity).maxBy(_._2.size)._1)
