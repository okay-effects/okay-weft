package weft.app

import java.nio.file.{Files, Path}

/** `weft skill install [dir]`: the skill of this repository (`skills/weft`, the Agent Skills format, tied to no agent) linked
 * into an agent's skills directory (default `~/.agents/skills`), so it is versioned with the language and never copied.
 * `weft skill path` prints where the skill lives; `weft skill status [dir]` says whether the link is in place. */
object SkillInstall:
  /** the folder `skills/weft` of the checkout the launcher runs from (WEFT_ROOT, else upwards from the working directory) */
  def source: Option[Path] =
    val start = sys.env.get("WEFT_ROOT").map(Path.of(_)).getOrElse(Path.of(sys.props.getOrElse("user.dir", ".")))
    Iterator.iterate(start.toAbsolutePath.normalize)(_.getParent).takeWhile(_ != null)
      .map(_.resolve("skills/weft")).find(p => Files.isRegularFile(p.resolve("SKILL.md")))

  def target(dir: Option[String]): Path =
    dir.map(Path.of(_)).getOrElse(Path.of(sys.props("user.home"), ".agents", "skills")).resolve("weft")

  /** (exit status, message) */
  def install(from: Path, to: Path): (Int, String) =
    if Files.isSymbolicLink(to) && Files.readSymbolicLink(to) == from then (0, s"already linked: $to -> $from")
    else if Files.exists(to, java.nio.file.LinkOption.NOFOLLOW_LINKS) then
      (1, s"$to exists and is not the link to $from; remove it first")
    else
      Files.createDirectories(to.getParent)
      Files.createSymbolicLink(to, from)
      (0, s"linked: $to -> $from")

  def main(args: Array[String]): Unit = args.toList match
    case "install" :: rest =>
      source match
        case None => System.err.println("no skills/weft found: run it inside the okay-weft checkout or set WEFT_ROOT"); sys.exit(1)
        case Some(from) =>
          val (status, message) = install(from, target(rest.headOption))
          (if status == 0 then System.out else System.err).println(message); if status != 0 then sys.exit(status)
    case "path" :: _ => println(source.map(_.toString).getOrElse("not found"))
    case "status" :: rest =>
      val to = target(rest.headOption)
      println(if Files.isSymbolicLink(to) then s"linked: $to -> ${Files.readSymbolicLink(to)}"
        else if Files.exists(to) then s"present, not a link: $to" else s"not installed: $to")
    case _ =>
      System.err.println("usage: weft skill install [dir]   (default ~/.agents/skills)\n       weft skill path\n       weft skill status [dir]")
      sys.exit(2)
