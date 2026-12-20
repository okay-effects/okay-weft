package weft.app

import _root_.mlx.llm.{Chat, Models}
import okay.effects.json.Json

import java.nio.file.{Files, Path, StandardCopyOption}
import scala.sys.process.*

/** `weft create`: a NEW MODEL from an existing one, written into the HuggingFace cache as `local/<name>` (so `weft run
 * local/<name>`, `weft serve`, and okay-mlx's `weft/local/<name>` find it). Nothing is copied: the files of the source
 * are linked, only config.json is the model's own.
 *
 *   weft create derive <name> --from <repo> --layers <spec>
 *       the source's layers applied as the spec says (`okay_layer_map`: a layer's weights serve several
 *       applications, each with its own cache). spec: `pairs` (each pair of layers twice the first), `repeat:A-B:N`
 *       (layers A..B run N times in a row, the others once), or numbers `0,1,1,2,...`
 *   weft create program <name> --from <repo> --source <File.scala>
 *       the model's own PROGRAM: a class extending `weft.models.LmFamily` with a constructor of the config's text
 *       (`LmFamily.builtin(config)` is the source architecture's ordinary meaning to delegate to), compiled against
 *       Weft's classpath into program.jar and named in config.json (`okay_program`). The source is refused when it
 *       names native access, processes, files or the network (a check of the text, NOT a sandbox: it stops an
 *       agent's slip, not an attacker — a program runs inside Weft's process, with its rights).
 *
 * Prints `created local/<name>` last. */
object Create:
  private val nameOk = "[A-Za-z0-9][A-Za-z0-9._-]*".r
  /** what a program's source may not say (SPEC rule: real resources only in handlers; a draft never declares an extern) */
  private val refused = Vector("extern", "java.lang.foreign", "java.lang.reflect", "ProcessBuilder", "sys.process",
    "Runtime.getRuntime", "System.load", "System.exit", "java.io.", "java.nio.file", "java.net", "scala.io.",
    "scala.sys", "jdk.", "sun.", "mlx.Mlx", "weft.mlx.")

  def main(args: Array[String]): Unit =
    def flag(n: String) = args.indexOf(n) match { case -1 => None; case i => args.lift(i + 1) }
    def need(n: String) = flag(n).getOrElse(sys.error(s"$n is needed"))
    args.toList match
      case "derive" :: name :: _ => derive(name, need("--from"), need("--layers"))
      case "program" :: name :: _ => program(name, need("--from"), Path.of(need("--source")))
      case "patch" :: name :: _ => patch(name, need("--from"), flag("--json").getOrElse("{}"), flag("--template").map(Path.of(_)))
      case _ => sys.error("usage: weft create derive <name> --from <repo> --layers <spec> | " +
        "weft create program <name> --from <repo> --source <File.scala> | weft create patch <name> --from <repo> [--json '{...}'] [--template <chat_template.jinja>]")

  private[app] def target(name: String): Path =
    require(nameOk.matches(name), s"a name of letters, digits, . _ - (not $name)")
    Models.hubCache.resolve(s"models--local--$name").resolve("snapshots").resolve("main")

  /** the new model's directory with the source's files linked, and the source's config.json text */
  private[app] def start(name: String, from: String, decoderOnly: Boolean = true): (Path, String) =
    val dst = target(name)
    val src = Main.resolve(from)
    val config = Files.readString(src.resolve("config.json"))
    val j = Json.fromText(config)
    require(!decoderOnly || weft.models.DecoderConfig.families(j("model_type").string),
      s"derive and program start from a decoder (${weft.models.DecoderConfig.families.mkString(", ")}), not ${j("model_type")}")
    require(j.field("okay_layer_map").isEmpty && j.field("okay_program").isEmpty, s"$from is itself a derived model")
    require(!Files.exists(dst), s"local/$name exists already")
    Files.createDirectories(dst)
    Files.list(src).forEach { f =>
      if f.getFileName.toString != "config.json" then Files.createSymbolicLink(dst.resolve(f.getFileName), f.toRealPath()) }
    (dst, config)

  private[app] def withKey(config: String, key: String, value: String): String =
    config.replaceFirst("\\{", s"{\n  \"$key\": $value,")

  def layerMap(spec: String, layers: Int): Vector[Int] =
    val map = spec.trim match
      case "pairs" => Vector.tabulate(layers)(i => 2 * (i / 2))
      case r if r.startsWith("repeat:") =>
        val Array(range, times) = r.stripPrefix("repeat:").split(':')
        val Array(a, b) = range.split('-').map(_.toInt)
        require(0 <= a && a <= b && b < layers && times.toInt >= 1, s"repeat:A-B:N inside 0..${layers - 1}")
        (0 until a).toVector ++ Vector.fill(times.toInt)(a to b).flatten ++ ((b + 1) until layers)
      case list => list.split(',').map(_.trim.toInt).toVector
    require(map.nonEmpty && map.forall(i => i >= 0 && i < layers), s"layers are numbers 0..${layers - 1}")
    map

  def derive(name: String, from: String, spec: String): Unit =
    val src = Main.resolve(from)
    val layers = Json.fromText(Files.readString(src.resolve("config.json")))("num_hidden_layers").int
    val map = layerMap(spec, layers)
    val (dst, config) = start(name, from)
    Files.writeString(dst.resolve("config.json"), withKey(config, "okay_layer_map", map.mkString("[", ", ", "]")))
    Files.writeString(dst.resolve("recipe.json"), Json.obj("kind" -> Json.Str("derive"), "from" -> Json.Str(from),
      "layers" -> Json.Str(spec), "applications" -> Json.num(map.size)).render)
    println(s"$name: ${map.size} applications over ${map.distinct.size} layers' weights of $from")
    println(s"created local/$name")

  /** `weft create patch`: the model's program as DATA (`okay_patch`: eos, add_eos, logit_scale — see `Patch`): the same
   * on the JVM and natively, with no code to compile or to trust */
  def patch(name: String, from: String, json: String, template: Option[Path] = None): Unit =
    val p = Json.fromText(json)
    val parsed = weft.models.Patch.parse(p) // refused here when it says what a patch cannot
    require(!parsed.isEmpty || template.isDefined, "a patch says something: --json '{...}' or --template <file>")
    val text = template.map(f => Files.readString(f))
    val (dst, config) = start(name, from, decoderOnly = false)
    try
      require(Json.fromText(config).field("okay_patch").isEmpty, s"$from is itself patched")
      Files.writeString(dst.resolve("config.json"),
        if parsed.isEmpty then config else withKey(config, "okay_patch", p.render))
      // a patch the family cannot take (layer_scale on a hybrid model) is refused here, not at the first run
      weft.models.LmFamily.parse(Files.readString(dst.resolve("config.json")))
      // the template: chat_template.jinja is the one the chat reads first; it replaces the source's (a link) with a file of its own
      text.foreach { t =>
        Files.deleteIfExists(dst.resolve("chat_template.jinja"))
        Files.writeString(dst.resolve("chat_template.jinja"), t)
        // a template that does not render a question is no template: refused before the model exists
        val shown = Chat.load(dst).ask("What is 2+2?", Map.empty)
        require(shown.nonEmpty, "the template renders nothing")
      }
      Files.writeString(dst.resolve("recipe.json"), Json.obj("kind" -> Json.Str("patch"), "from" -> Json.Str(from),
        "patch" -> p, "template" -> Json.Str(template.fold("")(_.toString))).render)
      println(s"created local/$name")
    catch case e: Throwable =>
      def rm(q: Path): Unit = { if Files.isDirectory(q) && !Files.isSymbolicLink(q) then Files.list(q).forEach(rm); Files.deleteIfExists(q) }
      rm(dst.getParent.getParent)
      throw e

  /** the class a program's source defines; an error in words when it reaches out or has none (nothing is compiled) */
  def programClass(text: String): String =
    refused.find(text.contains).foreach(w => sys.error(s"the source says `$w`: a program asks effects, it does not reach out"))
    "(?m)^\\s*(?:final\\s+)?class\\s+(\\w+)\\s*\\(\\s*\\w+\\s*:\\s*String\\s*\\)\\s+extends\\s+(?:weft\\.models\\.)?LmFamily"
      .r.findFirstMatchIn(text).map(_.group(1))
      .getOrElse(sys.error("the source needs `class <Name>(config: String) extends LmFamily`"))

  def program(name: String, from: String, source: Path): Unit =
    val text = Files.readString(source)
    val cls = programClass(text)
    val (dst, config) = start(name, from)
    try
      Files.copy(source, dst.resolve("Program.scala"), StandardCopyOption.REPLACE_EXISTING)
      val jar = dst.resolve("program.jar")
      val cp = sys.props("java.class.path")
      val out = scala.collection.mutable.ArrayBuffer.empty[String]
      val code = Process(Seq("scala-cli", "--power", "package", "--library", "--server=false", "-S", "3.3.8", "--jar", cp,
        "-f", "-o", jar.toString, dst.resolve("Program.scala").toString)).!(ProcessLogger(out += _, out += _))
      if code != 0 then sys.error("the program does not compile:\n" + out.mkString("\n"))
      Files.writeString(dst.resolve("config.json"), withKey(config, "okay_program",
        Json.obj("jar" -> Json.Str(jar.toString), "class" -> Json.Str(cls)).render))
      Files.writeString(dst.resolve("recipe.json"), Json.obj("kind" -> Json.Str("program"), "from" -> Json.Str(from),
        "class" -> Json.Str(cls)).render)
      println(s"created local/$name")
    catch case e: Throwable =>
      // a half-made model is no model: its directory goes
      def rm(p: Path): Unit = { if Files.isDirectory(p) && !Files.isSymbolicLink(p) then Files.list(p).forEach(rm); Files.deleteIfExists(p) }
      rm(dst.getParent.getParent)
      throw e
