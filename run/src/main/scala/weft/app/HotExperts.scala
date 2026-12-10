package weft.app

import _root_.mlx.{Arr, Scope}
import _root_.mlx.llm.{ExpertCache, SafeTensors}
import weft.mlx.ExpertTier

import java.nio.file.Path

/** THE HOT-EXPERTS TIER over mlx-scala's `ExpertCache`: each layer keeps `slots` of its experts in memory buffers (the
 * rest stay in the files, read as picked into the least recently used slot). The layers are found by the files' names:
 * every `….switch_mlp` that has gate_proj, up_proj and down_proj stacked over the experts. */
final class HotExperts(dir: Path, slots: Int) extends ExpertTier:
  private val own = new Scope
  private val located = SafeTensors.shards(dir).flatMap(p => SafeTensors.locate(p)).toMap
  private val pattern = """(.*\.switch_mlp)\.gate_proj\.weight""".r
  private val caches: Map[String, ExpertCache] =
    located.keys.collect { case pattern(prefix) => prefix }.toVector.sorted.flatMap { prefix =>
      val parts = for m <- Vector("gate_proj", "up_proj", "down_proj"); t <- Vector("weight", "scales", "biases")
        yield located(s"$prefix.$m.$t")
      val experts = parts.head.shape.head
      if slots >= experts then None else Some(prefix -> ExpertCache(slots, experts, parts, own))
    }.toMap

  def enabled: Boolean = caches.nonEmpty

  def resident(prefix: String, ids: Array[Int]): Option[(Vector[Arr], Array[Int])] =
    caches.get(prefix).filter(c => ids.distinct.length <= c.slots).map(c => (c.buffers, c.slotsOf(ids)))

  override def residents(prefix: String): Option[Array[Boolean]] = caches.get(prefix).map(_.residentFlags)

  /** (hits, misses) over every layer */
  def counts: (Long, Long) = (caches.values.map(_.hits).sum, caches.values.map(_.misses).sum)

  override def close(): Unit =
    if sys.env.contains("WEFT_PROFILE") then System.err.println(s"[experts] hits ${counts._1}, misses ${counts._2}")
    caches.values.foreach(_.close())
    own.close()
