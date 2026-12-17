package weft.graph.loop

import okay.effects.json.Json
import weft.graph.{Chat, Run}
import java.nio.file.{Files, Path}

/** THE REAL HOST: the model's writer is a chat on the gateway; what has an exact solver needs nothing else. A class
 * without a solver exits with that said (coverage is measured, not hidden). */
final class ChatHost(chat: Chat, budget: Int = 1800) extends Host:
  val tokens = java.util.concurrent.atomic.AtomicInteger(0)
  def writeModel: Modeller.Writer = (system, prose, history) =>
    val template = SchDoc.describe(ModelJson.schema)
    val (reply, n) = chat.ask(system + "\nThe JSON is one of these shapes:\n" + template,
      prose + (if history.nonEmpty then "\n" + history else ""), budget)
    tokens.addAndGet(n); reply
  def hypothesise(p: Problem): List[Hypothesis] = Nil
  def check(h: Hypothesis, slice: Map[String, String]): Verdict = Verdict.Failed(h.id, "no model check yet")
  def diagnose(p: Problem, verdicts: List[Verdict]): Analysis = Analysis.Exit("every hypothesis was refuted")
  def amend(p: Problem, cause: String): Option[Problem] = None

/** the loop over a tasks file, the output in the format `Analyze` reads (the same as `agentic`) */
@main def looprun(endpoint: String, model: String, tasksFile: String, out: String, limit: String = "1000"): Unit =
  val tasks = Files.readAllLines(Path.of(tasksFile)).toArray.toList.map(_.toString).filter(_.trim.nonEmpty).take(limit.toInt).map { l =>
    val j = Json.fromText(l); (j("id").string, j("prompt").string) }
  val done = Run.done(Path.of(out))
  val w = Files.newBufferedWriter(Path.of(out), java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND)
  val runs = Path.of(out).toAbsolutePath.getParent.resolve("loop-" + Path.of(out).getFileName.toString.stripSuffix(".jsonl"))
  tasks.zipWithIndex.filterNot((t, _) => done(t._1)).foreach { case ((id, prose), n) =>
    val t0 = System.nanoTime()
    val host = ChatHost(new Chat(endpoint, model))
    val r = try Loop.run(id, prose, host, Store.disk(runs))
      catch case e: Exception => Result.Exited(s"error: ${e.getMessage}", 0)
    val (answer, ending) = r match
      case Result.Answered(v, _, _) => (v.toString, "answered")
      case Result.Exited(why, _) => ("", why.take(120))
    w.write(Json.obj("id" -> Json.str(id), "answer" -> Json.str(answer), "tokens" -> Json.num(host.tokens.get),
      "planner" -> Json.num(0), "executors" -> Json.num(host.tokens.get), "nodes" -> Json.num(1),
      "ending" -> Json.str(ending)).render + "\n"); w.flush()
    System.err.println(f"[${n + 1}/${tasks.size}] $id: $answer ($ending, ${host.tokens.get} tokens, ${(System.nanoTime() - t0) / 1e9}%.0f s)") }
  w.close()
