package weft.organs.bench

import _root_.mlx.llm.{Chat, Models}
import okay.effects.json.Json
import okay.frames.{Choice, Hole}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.app.Open
import weft.models.*
import weft.organs.Weigh

import java.nio.file.Files

/** a model on the GPU as the reader of organs: its program, the prompt of one field, the run of a weighing */
final class Host(val repo: String):
  type App[X] = (Weigh + Tensor + Throws % ShapeError)[X]
  type Below[X] = (Tensor + Throws % ShapeError)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  private val dir = Models.snapshot(repo).getOrElse(sys.error(s"$repo is not in the cache"))
  private val chat = Chat.load(dir)
  private val family = LmFamily.parse(Files.readString(dir.resolve("config.json")))
  private val backend = Open.backend(dir, family)
  private val catalog = Catalog.fromDirectory(dir)

  def on[A](p: A ! Below): A =
    run(Throws.run(Tensor.handler[Below, Failing, A](backend)(p))).fold(e => sys.error(e.message), identity)

  val lm: Lm = on(family.load[Below](catalog))

  private def message(role: String, content: String) = Json.obj("role" -> Json.Str(role), "content" -> Json.Str(content))

  /** `lines`: what an option means; a hole whose options have lines lists one a line */
  def context(task: String, lines: Map[String, String] = Map.empty)(
      text: String, chosen: Vector[Choice], hole: Hole): Vector[Int] =
    val options =
      if !hole.options.exists(lines.contains) then s"Options: ${hole.options.mkString(", ")}"
      else hole.options.map(o => lines.get(o).fold(s"- $o")(l => s"- $o: $l")).mkString("Options:\n", "\n", "")
    val before = chosen.map(c => s"${c.hole}: ${c.option}\n").mkString
    val user = s"$task\nQuestion: $text\n${before}Field: ${hole.name}\n$options\n" +
      "Answer with one option and nothing else."
    chat.prompt(Vector(message("system", "You read a question's meaning one field at a time."),
      message("user", user)), Nil, Map("enable_thinking" -> false)).toVector

  def option(o: String): Vector[Int] = chat.tokenizer.encode(o).toVector

  def close(): Unit = backend.close()
