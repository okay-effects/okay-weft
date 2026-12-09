package weft.app

import _root_.mlx.llm.Models
import okay.effects.json.Json
import weft.models.Sampling

/** `weft chat [model]`: the interactive shell, v0. A plain line goes to the model with the conversation so far; a
 * line starting with `/` is a command. (SPEC §README: the commands are to become effects with handlers, the shell
 * only parsing and forwarding; today they are functions of this class.) Input ends at end of file (Ctrl-D). */
final class Shell(initial: Option[String], in: () => String | Null, out: String => Unit):
  private var engine: Option[Engine] = None
  private var messages = Vector.empty[Json]
  private var thinking = false
  private var max = 512
  private var sampling = Sampling.greedy

  private def use(name: String): Unit =
    engine.foreach(_.close())
    engine = None
    try
      val (repo, adapter) = Main.withAdapter(name)
      val e = Engine(name, Main.resolve(repo), adapter)
      engine = Some(e)
      messages = Vector.empty
      out(s"using $name\n")
    catch case ex: Exception => out(s"cannot use $name: ${ex.getMessage}\n")

  private def say(e: Engine, text: String): Unit =
    messages :+= Json.obj("role" -> Json.str("user"), "content" -> Json.str(text))
    val prompt = e.chat.prompt(messages, Nil, if thinking then Map.empty else Map("enable_thinking" -> false)).toVector
    val made = Vector.newBuilder[Int]
    var shown = ""
    val t0 = System.nanoTime()
    var first = 0L
    val tokens = e.generate(prompt, max, sampling = sampling, onToken = { t =>
      if first == 0L then first = System.nanoTime()
      made += t
      val s = e.chat.tokenizer.decode(made.result())
      if !s.endsWith("�") && s.length > shown.length then { out(s.substring(shown.length)); shown = s } })
    val s = e.chat.tokenizer.decode(tokens)
    messages :+= Json.obj("role" -> Json.str("assistant"), "content" -> Json.str(s))
    val rate = if tokens.length > 1 then (tokens.length - 1) / ((System.nanoTime() - first) / 1e9) else 0.0
    out(f"\n[${tokens.length} tokens, $rate%.1f tok/s]\n")

  private val help =
    """/models            the models in the cache
      |/use <model>       choose the model (a name from /models, or a directory)
      |/clear             forget the conversation
      |/think on|off      the model's reasoning shown (Qwen3) or not
      |/temp <t> [top_p] [top_k]   sampling (0: greedy, the default)
      |/tokens <n>        the most a reply may take
      |/help              this
      |end of input (Ctrl-D) leaves
      |""".stripMargin

  private def command(line: String): Unit = line.split("\\s+").toList match
    case "/models" :: _ => out(Main.runnable().map(_.stripPrefix("mlx-community/")).mkString("\n") + "\n")
    case "/use" :: name :: _ => use(name)
    case "/clear" :: _ => messages = Vector.empty; out("cleared\n")
    case "/think" :: v :: _ => thinking = v == "on"; out(s"thinking ${if thinking then "on" else "off"}\n")
    case "/temp" :: t :: rest => scala.util.Try(t.toFloat).toOption match
      case Some(v) =>
        sampling = Sampling(v, rest.lift(1).flatMap(_.toIntOption).getOrElse(0),
          rest.headOption.flatMap(_.toFloatOption).getOrElse(1f), scala.util.Random.nextInt(1 << 20))
        out(s"temperature $v\n")
      case None => out("a number\n")
    case "/tokens" :: n :: _ => scala.util.Try(n.toInt).toOption match
      case Some(v) if v > 0 => max = v; out(s"replies of at most $v tokens\n")
      case _ => out("a positive number\n")
    case "/help" :: _ => out(help)
    case other :: _ => out(s"no command $other (/help)\n")
    case Nil =>

  def run(): Unit =
    initial.foreach(use)
    out("weft: /help for commands\n")
    var line = in()
    while line != null do
      val text = line.nn.trim
      if text.startsWith("/") then command(text)
      else if text.nonEmpty then
        engine match
          case Some(e) => say(e, text)
          case None => out("no model: /models, then /use <model>\n")
      line = in()
    engine.foreach(_.close())

object Shell:
  def main(args: Array[String]): Unit =
    val s = Shell(args.headOption, () => scala.io.StdIn.readLine(), x => { print(x); Console.out.flush() })
    s.run()
