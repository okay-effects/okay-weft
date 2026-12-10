package weft.mlx

import _root_.mlx.Arr

/** HOT EXPERTS (SPEC §15.1): the tier of a mixture-of-experts layer's expert weights. The program asks for the experts
 * of a layer (`GatherQMatMul`) and is not told where they are; the backend, for a decode step's few picks, asks this tier
 * to make them resident and computes on the slots. The policy (how many slots, which expert goes out) is the tier's. */
trait ExpertTier:
  /** the layer `prefix` (`…mlp.switch_mlp`): its slot buffers — gate, up, down, each weight, scales, biases (9) — and the
   * slots of `ids` (each read in if it was not there). None: the layer is not on this tier, or `ids` name more experts
   * than there are slots (a pass of several tokens runs on all the experts, mapped) */
  def resident(prefix: String, ids: Array[Int]): Option[(Vector[Arr], Array[Int])]
  /** whether any layer is on this tier at all (a backend with none must not read the picks to the host) */
  def active: Boolean = true
  /** the experts of the layer `prefix` that sit in a slot now (None: not on this tier) */
  def residents(prefix: String): Option[Array[Boolean]] = None
  /** the tier's resources given back */
  def close(): Unit = ()

object ExpertTier:
  val none: ExpertTier = new ExpertTier:
    override def active: Boolean = false
    def resident(prefix: String, ids: Array[Int]): Option[(Vector[Arr], Array[Int])] = None
