package weft.app

import okay.effects.json.Json

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardOpenOption}
import java.security.MessageDigest

/** THE WORKSHOP'S STORE (README "Agents are part of the language", `specs/agent-door.md` 3.2, step 1): versions of a model's
 * source, names that point at one version, and a log nobody rewrites.
 *
 *  - a VERSION is content, named by the SHA-256 of it (the first 16 hex digits): the same text is the same version; nothing
 *    is ever overwritten, so a draft cannot damage what is live;
 *  - an ALIAS (`live`, `stable`, ...) is only the last `alias` event of its name in the log: the log is the single truth, there
 *    is no second file that could disagree with it;
 *  - a ROLLBACK is one more event that points the alias at the version it had before: the way back is in the log as well;
 *  - the LOG (`log.jsonl`) is append-only; every event says who (`by`), when, and why.
 *
 * A gate decides whether an alias may move (step 4: okay-guard for new native code); here it is a function of
 * (name, from, to), and the default lets everything through. */
final class Workshop(val root: Path, policy: Workshop.Policy = Workshop.Open,
                     materialize: (String, String) => Either[String, Unit] = (_, _) => Right(())):
  private val versions = root.resolve("versions")
  private val logFile = root.resolve("log.jsonl")
  Files.createDirectories(versions)

  import Workshop.*

  /** the version of this content, stored (once); `parent` is the version it was made from, if any */
  def commit(content: String, parent: Option[String], by: String, note: String = ""): Either[String, String] =
    parent.filterNot(has) match
      case Some(p) => Left(s"unknown parent version `$p`")
      case None =>
        val id = digest(content)
        val file = versions.resolve(id)
        if !Files.exists(file) then
          val tmp = Files.createTempFile(versions, ".tmp", "")
          Files.writeString(tmp, content, UTF_8)
          Files.move(tmp, file, java.nio.file.StandardCopyOption.ATOMIC_MOVE)
        append("commit", by, note, "id" -> id, "parent" -> parent.getOrElse(""))
        Right(id)

  def has(id: String): Boolean = id.matches("[0-9a-f]{16}") && Files.isRegularFile(versions.resolve(id))

  def read(id: String): Option[String] = if has(id) then Some(Files.readString(versions.resolve(id), UTF_8)) else None

  /** where the alias points now */
  def alias(name: String): Option[String] = aliases.get(name)

  /** the versions a rollback can still reach: every version in the history of an alias (the current ones included) */
  def reachable: Set[String] = fold.map((_, history) => history.values.flatten.toSet).getOrElse(Set.empty)

  /** every alias and its version, folded from the log */
  def aliases: Map[String, String] = fold.map { (cur, _) => cur }.getOrElse(Map.empty)

  /** move an alias to a version the gate lets it go to; the event keeps what it moved from */
  def point(name: String, id: String, by: String, why: String): Either[String, Unit] =
    if !name.matches("[A-Za-z0-9_.-]{1,64}") then Left(s"bad alias name `$name`")
    else if !has(id) then Left(s"unknown version `$id`")
    else
      val from = alias(name)
      // the gate first, then the model the version stands for is made (a gateway serving the alias finds it there), then the move
      policy.gate(this, name, from, id).flatMap(_ => materialize(id, read(id).getOrElse(""))).map { _ =>
        append("alias", by, why, "name" -> name, "id" -> id, "from" -> from.getOrElse("")) }

  /** the alias back to the version it had before its last move; the move back is an event too */
  def rollback(name: String, by: String, why: String): Either[String, String] =
    fold.flatMap { (_, history) => history.get(name).flatMap(_.dropRight(1).lastOption) } match
      case None => Left(s"`$name` has nothing to go back to")
      case Some(prev) =>
        // no gate: the way back is to a version that was live, and a way back that can be refused is no way back
        val from = alias(name)
        append("rollback", by, why, "name" -> name, "id" -> prev, "from" -> from.getOrElse("")); Right(prev)

  /** the numbers of a compare for a version (`Compare.Diff.toJson`), kept in the log: what a gate reads */
  def report(id: String, by: String, noWorse: Boolean, summary: String): Either[String, Unit] =
    if !has(id) then Left(s"unknown version `$id`")
    else { append("report", by, summary, "id" -> id, "noWorse" -> noWorse.toString); Right(()) }

  /** an approval of a version by someone the policy lets approve (the agent that made the draft is not one of them) */
  def approve(id: String, by: String, why: String): Either[String, Unit] =
    if !has(id) then Left(s"unknown version `$id`")
    else if !policy.mayApprove(by) then Left(s"`$by` may not approve")
    else { append("approve", by, why, "id" -> id); Right(()) }

  /** the last report of a version: did it come out no worse than its reference? */
  def lastReport(id: String): Option[Boolean] =
    log.reverseIterator.find(e => e("kind").string == "report" && e("id").string == id).map(_("noWorse").string == "true")

  def approved(id: String): Boolean = log.exists(e => e("kind").string == "approve" && e("id").string == id)

  /** the whole log, oldest first */
  def log: Vector[Json] =
    if !Files.exists(logFile) then Vector.empty
    else Files.readAllLines(logFile, UTF_8).toArray.toVector.map(_.toString).filter(_.nonEmpty).map(Json.fromText)

  /** the current aliases and, for each name, the versions it pointed at in order (the last is the current one) */
  private def fold: Option[(Map[String, String], Map[String, Vector[String]])] =
    val moves = log.filter(e => Set("alias", "rollback")(e("kind").string))
    // a rollback leaves the history one step shorter: the version it left is dropped, the one it returns to is current
    val history = moves.foldLeft(Map.empty[String, Vector[String]]) { (h, e) =>
      val n = e("name").string; val id = e("id").string
      val was = h.getOrElse(n, Vector.empty)
      h.updated(n, if e("kind").string == "rollback" then was.dropRight(1) else was :+ id) }
    Some((history.collect { case (n, v) if v.nonEmpty => n -> v.last }, history))

  private def append(kind: String, by: String, note: String, more: (String, String)*): Unit =
    val seq = if Files.exists(logFile) then Files.readAllLines(logFile, UTF_8).size + 1 else 1
    val line = Json.obj((Vector("seq" -> Json.num(seq), "at" -> Json.str(java.time.Instant.now.toString),
      "kind" -> Json.str(kind), "by" -> Json.str(by), "note" -> Json.str(note)) ++ more.map((k, v) => k -> Json.str(v)))*)
    Files.writeString(logFile, line.render + "\n", UTF_8, StandardOpenOption.CREATE, StandardOpenOption.APPEND)

object Workshop:
  /** who decides what may move: `gate` says whether `name` may move from a version (or nowhere) to another (Left says why
   * not), `mayApprove` who may approve a version. The agent never chooses its policy: the server's owner does. */
  trait Policy:
    def gate(w: Workshop, name: String, from: Option[String], to: String): Either[String, Unit]
    def mayApprove(by: String): Boolean
  object Open extends Policy:
    def gate(w: Workshop, name: String, from: Option[String], to: String): Either[String, Unit] = Right(())
    def mayApprove(by: String): Boolean = true

  /** THE STANDARD POLICY: a protected alias (`live`) takes only a version whose last compare came out no worse than its
   * reference, and a `program` (code that runs inside the process) also needs an owner's approval; other aliases are free,
   * they are where drafts are kept */
  final class Standard(owners: Set[String], protectedAliases: Set[String] = Set("live")) extends Policy:
    def mayApprove(by: String): Boolean = owners(by)
    def gate(w: Workshop, name: String, from: Option[String], to: String): Either[String, Unit] =
      if !protectedAliases(name) then Right(())
      else
        val program = w.read(to).exists(t => scala.util.Try(okay.effects.json.Json.fromText(t)("kind").string).toOption.contains("program"))
        w.lastReport(to) match
          case None => Left(s"`$name` takes a version with a compare against its reference: none for `$to`")
          case Some(false) => Left(s"the last compare of `$to` is worse than its reference")
          case Some(true) if program && !w.approved(to) => Left(s"`$to` is a program (code): an owner's approval is needed")
          case Some(true) => Right(())

  def root: Path = sys.env.get("WEFT_WORKSHOP_DIR").map(Path.of(_))
    .getOrElse(Path.of(sys.props("user.home"), ".cache", "weft", "workshop"))

  /** the model a version is served as, once an alias points at it: `local/ws-<version>` (`weft/local/ws-<version>` on the gateway) */
  def modelOf(id: String): String = s"local/ws-$id"

  def digest(content: String): String =
    MessageDigest.getInstance("SHA-256").digest(content.getBytes(UTF_8)).take(8).map(b => f"${b & 0xff}%02x").mkString
