package weft.app

import okay.effects.json.Json

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** A DRAFT (Workshop step 2): the recipe of a model as data, the text a Workshop version holds. Three kinds, the three of
 * `weft create`:
 *
 *   {"kind":"derive","from":"<repo>","layers":"pairs"}
 *   {"kind":"patch","from":"<repo>","patch":{"add_eos":[3]},"template":"<chat template text, optional>"}
 *   {"kind":"program","from":"<repo>","source":"class X(config: String) extends weft.models.LmFamily ..."}
 *
 * `check` says what is wrong with a draft without making a model or touching a live one; `run` makes the draft a model
 * under a name of its own (`local/draft-<version>`), asks it in a budgeted child process, and removes it again. */
object Draft:
  final case class Report(errors: List[String]):
    def ok: Boolean = errors.isEmpty

  private def attempt[A](f: => A): Either[String, A] =
    try Right(f) catch case e: Exception => Left(Option(e.getMessage).getOrElse(e.toString))

  def check(text: String): Report =
    val parsed = attempt(Json.fromText(text))
    parsed match
      case Left(e) => Report(List(s"not JSON: $e"))
      case Right(j) =>
        val checked = for
          kind <- attempt(j("kind").string)
          from <- attempt(j("from").string)
          dir <- attempt(Main.resolve(from))
          _ <- kind match
            case "derive" => attempt {
              val layers = Json.fromText(Files.readString(dir.resolve("config.json")))("num_hidden_layers").int
              Create.layerMap(j("layers").string, layers) }
            case "patch" => attempt {
              val config = Files.readString(dir.resolve("config.json"))
              val p = j("patch")
              val parsedPatch = weft.models.Patch.parse(p)
              require(!parsedPatch.isEmpty || j.field("template").isDefined, "a patch says something: `patch` or `template`")
              weft.models.LmFamily.parse(if parsedPatch.isEmpty then config else Create.withKey(config, "okay_patch", p.render)) }
            case "program" => attempt(Create.programClass(j("source").string))
            case k => Left(s"unknown kind `$k` (derive, patch, program)")
        yield ()
        Report(checked.left.toOption.toList)

  /** a model's name for a draft: the version's id, so the same draft is the same model and two drafts never meet */
  def modelName(version: String): String = s"draft-$version"

  /** the budget of a run: seconds of time, megabytes of heap, tokens of reply */
  final case class Budget(seconds: Int = 120, heapMb: Int = 2048, maxTokens: Int = 128)

  /** a `weft` launcher to run the child with, set by a host that is not a JVM with Weft's classpath (the okay-mlx gateway is a
   * native binary): the child is then `<launcher> run <model> <prompt> ..`, its heap limited through JAVA_TOOL_OPTIONS */
  @volatile var launcher: Option[Seq[String]] = None

  /** what the child runs: this process's Java with native access and the MLX library it was given, its own heap, Weft's `run`;
   * or the launcher a host gave */
  def command(model: String, prompt: String, b: Budget): Seq[String] =
    val tail = Seq("run", model, prompt, "--max", b.maxTokens.toString, "--no-think")
    launcher match
      case Some(l) => Seq("env", s"JAVA_TOOL_OPTIONS=-Xmx${b.heapMb}m") ++ l ++ tail
      case None =>
        val javaBin = Path.of(sys.props("java.home"), "bin", "java").toString
        val lib = sys.props.get("okm.lib").map(l => s"-Dokm.lib=$l").toSeq
        javaBin +: (Seq("--enable-native-access=ALL-UNNAMED", "-Xss16m") ++ lib ++ Seq(s"-Xmx${b.heapMb}m", "-cp",
          sys.props("java.class.path"), "weft.app.Main") ++ tail)

  /** the draft made into the model `local/<name>`; Left: why not */
  def make(text: String, name: String): Either[String, Unit] =
    val report = check(text)
    if !report.ok then Left(report.errors.mkString("; "))
    else attempt {
      val j = Json.fromText(text)
      val from = j("from").string
      j("kind").string match
        case "derive" => Create.derive(name, from, j("layers").string)
        case "patch" =>
          val template = j.field("template").map { t =>
            val f = Files.createTempFile("template", ".jinja"); Files.writeString(f, t.string); f }
          Create.patch(name, from, j.field("patch").map(_.render).getOrElse("{}"), template)
        case _ =>
          val f = Files.createTempFile("Program", ".scala"); Files.writeString(f, j("source").string)
          Create.program(name, from, f) }

  /** the draft as a model for the length of `use`, in its own name; removed after it on any ending */
  def withModel[A](text: String, version: String)(use: String => A): Either[String, A] =
    val name = modelName(version)
    make(text, name).map { _ => try use(s"local/$name") finally remove(name) }

  /** a version made a model that stays (`Workshop.modelOf`), so that an alias can be served: once, whoever promotes it */
  def keep(version: String, text: String): Either[String, Unit] =
    val name = s"ws-$version"
    if Files.exists(Create.target(name).resolve("config.json")) then Right(()) else make(text, name)

  /** the draft asked once, in its own process */
  def run(text: String, version: String, prompt: String, b: Budget = Budget(),
          launch: (Seq[String], Long) => Sandbox.Outcome = (c, ms) => Sandbox.run(c, ms)): Either[String, Sandbox.Outcome] =
    withModel(text, version)(model => launch(command(model, prompt, b), b.seconds * 1000L))

  /** THE GARBAGE OF PROMOTIONS: the models `local/ws-<version>` no alias can reach any more (no history of an alias holds the
   * version) and nobody made or used for `graceHours` (a gateway's session keeps its version up to 6 hours, a running
   * process holds its files open). Returns the versions removed (or, with `dry`, the ones that would be). */
  def collect(w: Workshop, graceHours: Long = 24, dry: Boolean = false, hub: Path = _root_.mlx.llm.Models.hubCache): Vector[String] =
    val keep = w.reachable
    val limit = System.currentTimeMillis() - graceHours * 3600 * 1000
    val prefix = "models--local--ws-"
    if !Files.isDirectory(hub) then Vector.empty
    else
      val dirs = Files.list(hub)
      try dirs.iterator.asScala.toVector.filter(d => d.getFileName.toString.startsWith(prefix)).flatMap { d =>
        val id = d.getFileName.toString.stripPrefix(prefix)
        if keep(id) || Files.getLastModifiedTime(d).toMillis > limit then None
        else { if !dry then rmTree(d); Some(id) } }.sorted
      finally dirs.close()

  private def rmTree(q: Path): Unit =
    if Files.isDirectory(q) && !Files.isSymbolicLink(q) then Files.list(q).forEach(rmTree)
    Files.deleteIfExists(q)

  /** the draft's model directory goes; the files it linked belong to its source and stay */
  def remove(name: String): Unit =
    def rm(q: Path): Unit =
      if Files.isDirectory(q) && !Files.isSymbolicLink(q) then Files.list(q).forEach(rm)
      Files.deleteIfExists(q)
    val dir = Create.target(name).getParent.getParent
    if Files.exists(dir) then rm(dir)
