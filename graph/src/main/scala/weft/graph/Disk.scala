package weft.graph

import okay.effects.json.Json

import java.nio.file.{Files, Path}

/** THE STORE ON DISK (SPEC §17.5): `<root>/<run>/plan.json`, `nodes/<id>.json` (the result), `nodes/<id>.trace` (the whole
 * reasoning). A trace is read again only when recalled. */
final class Disk(val dir: Path) extends Store.Host:
  Files.createDirectories(dir.resolve("nodes"))
  private def safe(id: Id) = id.value.replaceAll("[^A-Za-z0-9_.-]", "_")
  def savePlan(p: Plan, problem: String): Unit =
    Files.writeString(dir.resolve("plan.json"), Json.pretty(Render.plan(p)))
    if !Files.exists(dir.resolve("problem.txt")) then Files.writeString(dir.resolve("problem.txt"), problem)
  def put(r: Result): Unit =
    Files.writeString(dir.resolve("nodes").resolve(safe(r.id) + ".json"), Json.pretty(Render.result(r)))
    Files.writeString(dir.resolve("nodes").resolve(safe(r.id) + ".trace"), r.trace)
  def recall(id: Id): Option[String] =
    val f = dir.resolve("nodes").resolve(safe(id) + ".trace")
    if Files.exists(f) then Some(Files.readString(f)) else None

object Disk:
  def root: Path = sys.env.get("WEFT_GRAPH_DIR").map(Path.of(_))
    .getOrElse(Path.of(sys.props("user.home"), ".cache", "weft", "graphs"))
  def fresh(): Disk =
    val stamp = java.time.LocalDateTime.now().format(java.time.format.DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss"))
    new Disk(root.resolve(s"$stamp-${System.nanoTime() % 100000}-${java.util.UUID.randomUUID().toString.take(8)}"))
