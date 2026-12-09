package weft.app

import okay.effects.json.Json

import java.nio.file.{Files, Path}

/** A MODEL WHOSE PROGRAM IS A JAR (`weft create program`: a JVM class) cannot run in a native binary, which has no
 * class loader. The native build hands the whole command to the JVM build (`bin/weft`: WEFT_JVM_LAUNCHER, else
 * `../okay-weft/bin/weft`, `~/work/my/okay-weft/bin/weft`, `~/.okay-weft/bin/weft`) as a child with the same terminal,
 * and exits with its status. Models without a jar program never come here. */
object Sidecar:
  private def launcher: Option[Path] =
    val home = Path.of(sys.props("user.home"))
    (sys.env.get("WEFT_JVM_LAUNCHER").map(Path.of(_)).toVector ++ Vector(
      Path.of(sys.props.getOrElse("user.dir", ".")).toAbsolutePath.resolve("bin/weft"),
      home.resolve("work/my/okay-weft/bin/weft"), home.resolve(".okay-weft/bin/weft"))).find(Files.isExecutable)

  /** whether the model `name` (a directory or a cached repository) has a jar program */
  def needsJvm(name: String): Boolean =
    try Json.fromText(Files.readString(Main.resolve(name).resolve("config.json"))).field("okay_program").isDefined
    catch case _: Exception => false

  /** the command run by the JVM build when its first argument names a model with a jar program: the exit status, else None */
  def delegate(args: Array[String]): Option[Int] =
    args.toList match
      case cmd :: model :: _ if Set("run", "serve", "chat")(cmd) && needsJvm(model) =>
        val bin = launcher.getOrElse(sys.error(
          s"$model runs a program that is a JVM class: the JVM build of Weft (bin/weft) is needed (WEFT_JVM_LAUNCHER)"))
        System.err.println(s"[weft] $model has a JVM program: handed to $bin")
        Some(ProcessBuilder((bin.toString +: args.toSeq)*).inheritIO().start().waitFor())
      case _ => None
