package weft.models

import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*

/** A MODEL'S PROGRAM AS DATA (`okay_patch` in config.json): a built-in family with changes written as a value, so it
 * is the same on every platform (a jar program is a JVM class and is not). What a patch can say:
 *   `eos`      the stop tokens, replacing the family's
 *   `add_eos`  stop tokens added to the family's
 *   `logit_scale`  every logit multiplied by it (> 0 sharpens, < 1 flattens a draw; greedy picks are unchanged)
 * The family it changes is the config's `model_type` (`LmFamily.builtin`). */
final case class Patch(eos: Option[Set[Int]], addEos: Set[Int], logitScale: Option[Float]):
  def isEmpty: Boolean = eos.isEmpty && addEos.isEmpty && logitScale.isEmpty

object Patch:
  def parse(j: Json): Patch =
    def ints(k: String) = j.field(k).map(_.list.map(_.int).toSet)
    val scale = j.field("logit_scale").map(_.double.toFloat)
    require(scale.forall(s => s > 0f && s.isFinite), "logit_scale is a number above 0")
    val unknown = j.record.map(_._1).filterNot(Set("eos", "add_eos", "logit_scale"))
    require(unknown.isEmpty, s"a patch says eos, add_eos, logit_scale — not ${unknown.mkString(", ")}")
    Patch(ints("eos"), ints("add_eos").getOrElse(Set.empty), scale)

  /** `base` with the patch applied */
  def apply(base: LmFamily, p: Patch): LmFamily =
    if p.isEmpty then base
    else new LmFamily:
      def eos = p.eos.getOrElse(base.eos) ++ p.addEos
      override def loads(name: String) = base.loads(name)
      override def tier(dir: java.nio.file.Path) = base.tier(dir)
      def load[R[_]](cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Lm ! R =
        base.load[R](cat).map(inner => p.logitScale.fold(inner)(s => Scaled(inner, s)))

/** an `Lm` whose logits are multiplied by `by`; everything else is the inner model's */
final class Scaled(val inner: Lm, by: Float) extends Lm:
  type State = inner.State
  private def scaled[R[_]](r: (T, inner.State))(using In[Tensor, R], In[Throws % ShapeError, R]): (T, State) ! R =
    Tensor.scale[R](r._1, by).map(_ -> r._2)
  def fresh[R[_]](capacity: Int, extra: List[T])(using In[Tensor, R], In[Throws % ShapeError, R]): State ! R =
    inner.fresh[R](capacity, extra)
  def step[R[_]](ids: T, st: State, extra: List[T])(using In[Tensor, R], In[Throws % ShapeError, R]): (T, State) ! R =
    inner.step[R](ids, st, extra).flatMap(scaled[R])
  def stepMany[R[_]](tokens: Vector[Int], sts: Vector[State])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[State]) ! R =
    inner.stepMany[R](tokens, sts).flatMap(r => Tensor.scale[R](r._1, by).map(_ -> r._2))
  override def canVerify: Boolean = inner.canVerify
  override def stepAll[R[_]](ids: T, st: State, extra: List[T])(using In[Tensor, R], In[Throws % ShapeError, R]): (T, State) ! R =
    inner.stepAll[R](ids, st, extra).flatMap(scaled[R])
  override def canDraft: Boolean = inner.canDraft
  override def draft[R[_]](st: State, next: Int, k: Int, extra: List[T])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (Vector[Int], State) ! R = inner.draft[R](st, next, k, extra)
  override def snapshot[R[_]](st: State)(using In[Tensor, R], In[Throws % ShapeError, R]) = inner.snapshot[R](st)
  override def restore[R[_]](named: Map[String, T], meta: Map[String, String])(
      using In[Tensor, R], In[Throws % ShapeError, R]): Option[State] ! R = inner.restore[R](named, meta)
  def keep(st: State): List[T] = inner.keep(st)
  def length(st: State): Int = inner.length(st)
  def cut(st: State, len: Int): Option[State] = inner.cut(st, len)
