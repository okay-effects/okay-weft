package weft.app

import _root_.mlx.llm.{Chat, Models}
import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.mlx.MlxBackend
import weft.models.*

import java.nio.file.{Files, Path}

/** `weft`: run a model from the command line. A model is a directory with config.json and .safetensors, or a
 * HuggingFace repository already in the cache (`mlx-community/Qwen3-0.6B-4bit`, or just `Qwen3-0.6B-4bit`).
 *
 *   weft run <model> <prompt...> [--max N] [--no-think]
 *   weft models
 */
object Main:
  type Row[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]
  type Rest[X] = (Throws % ShapeError + Emit % Int)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  /** `<repo>+<adapter>`: the repository, and the adapter's file when it is there — OKAY_MLX_ADAPTERS or
   * ~/.okay-mlx/adapters, `<adapter>/<org>--<name>.safetensors` (okay-mlx's convention, so one adapter serves both
   * engines). A name whose adapter is not there is a repository name as it stands */
  def withAdapter(name: String): (String, Option[Path]) =
    name.lastIndexOf('+') match
      case -1 => (name, None)
      case i =>
        val (repo, a) = (name.take(i), name.drop(i + 1))
        val root = sys.env.get("OKAY_MLX_ADAPTERS").map(Path.of(_))
          .getOrElse(Path.of(sys.props("user.home"), ".okay-mlx", "adapters"))
        val file = root.resolve(a).resolve(repo.replace("/", "--") + ".safetensors")
        if a.nonEmpty && Files.exists(file) then (repo, Some(file)) else (name, None)

  def resolve(name: String): Path =
    val direct = Path.of(name)
    if Files.isDirectory(direct) && Files.exists(direct.resolve("config.json")) then direct
    else
      (Seq(name, "mlx-community/" + name).flatMap(r => Models.snapshot(r))).headOption
        .getOrElse(sys.error(s"no model $name: not a directory with config.json, not in the HuggingFace cache"))

  /** every repository in the HuggingFace cache (mlx-scala lists only the families it runs itself) */
  private def allCached(): Vector[String] =
    val cache = Models.hubCache
    if !Files.isDirectory(cache) then Vector.empty
    else
      val names = Files.list(cache).toArray.map(_.asInstanceOf[Path].getFileName.toString)
      names.filter(n => n.startsWith("models--") && !n.contains("Embedding")).map(_.stripPrefix("models--")
        .replaceFirst("--", "/")).sorted.toVector

  /** the models of the cache this program runs: a decoder family, quantized, its layers as the files hold them */
  def runnable(): Vector[String] = allCached().filter { r =>
    Models.snapshot(r).exists { d =>
      scala.util.Try {
        val j = Json.fromText(Files.readString(d.resolve("config.json")))
        // a layer map is the Decoder families' (Qwen3, Qwen2, Llama, Mistral)
        LmFamily.supported(j("model_type").string) && j.field("quantization").isDefined &&
          (j.field("okay_layer_map").isEmpty || DecoderConfig.families(j("model_type").string)) }.getOrElse(false) } }

  def main(args: Array[String]): Unit =
    // a jar program is a JVM class: the native build hands the command to the JVM build
    Sidecar.delegate(args) match
      case Some(status) => sys.exit(status)
      case None => dispatch(args)

  private def dispatch(args: Array[String]): Unit = args.toList match
    case "models" :: _ => runnable().foreach(println)
    case "families" :: _ => LmFamily.library.foreach((t, what) => println(f"$t%-12s $what"))
    case "serve" :: rest => Serve.main(rest.toArray)
    case "create" :: rest => Create.main(rest.toArray)
    case "chat" :: rest => Shell.main(rest.toArray)
    case "skill" :: rest => SkillInstall.main(rest.toArray)
    case "workshop" :: rest => WorkshopDoor.main(rest.toArray)
    case "run" :: model :: rest =>
      val max = flag(rest, "--max").map(_.toInt).getOrElse(256)
      val think = !rest.contains("--no-think")
      val prompt = rest.filterNot(a => a.startsWith("--") || flag(rest, "--max").contains(a)).mkString(" ")
      generate(resolve(model), prompt, max, think)
    case _ =>
      System.err.println("usage: weft run <model> <prompt...> [--max N] [--no-think]\n       weft models\n       weft skill install")
      sys.exit(2)

  private def flag(args: List[String], name: String): Option[String] =
    args.indexOf(name) match
      case -1 => None
      case i => args.lift(i + 1)

  def generate(dir: Path, question: String, max: Int, think: Boolean, out: String => Unit = s => print(s)): Unit =
    val chat = Chat.load(dir)
    val cfg = LmFamily.parse(Files.readString(dir.resolve("config.json")))
    val cat = Catalog.fromDirectory(dir)
    val prompt = chat.ask(question, if think then Map.empty else Map("enable_thinking" -> false)).toVector
    val backend = Open.backend(dir, cfg)
    val stops = chat.stops ++ cfg.eos
    val made = Vector.newBuilder[Int]
    var shown = ""
    val t0 = System.nanoTime()
    var first = 0L
    val result = run(Throws.run(Emit.each[Int, Rest, Failing, Vector[Int]] { t =>
      if first == 0L then first = System.nanoTime()
      made += t
      val text = chat.tokenizer.decode(made.result())
      // a character cut in the middle of its bytes is shown when it is whole
      if !text.endsWith("�") && text.length > shown.length then { out(text.substring(shown.length)); shown = text }
      pure(())
    }(Tensor.handler[Row, Rest, Vector[Int]](backend)(
      cfg.load[Row](cat).flatMap(_.generate[Row](prompt, max, stops))))))
    val end = System.nanoTime()
    out("\n")
    result match
      case Left(e) => System.err.println(s"refused: ${e.message}")
      case Right(tokens) =>
        val decode = math.max(tokens.length - 1, 1) / ((end - first) / 1e9)
        System.err.println(f"[weft] ${prompt.length} prompt tokens, first token in ${(first - t0) / 1e6}%.0f ms " +
          f"(load included), ${tokens.length} tokens, decode $decode%.1f tok/s")
    backend.close()
