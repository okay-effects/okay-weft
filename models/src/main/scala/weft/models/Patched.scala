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
 *   `logit_softcap`  c: the logits become c·tanh(logit / c) (after the scale): none above c in size
 *   `layer_scale`  {"<layer>": number}: that layer's (application's) attention and MLP outputs times the number before they join
 *              the residual stream — 0 skips the layer, 1 is as it was; the decoder families (Qwen3, Qwen2, Llama, Mistral, Phi, Gemma, MoE)
 *   `token_bias`  {"<token id>": number}: added to those tokens' logits (last): −20 forbids a token, +3 favours it
 *   `writes`   [{"layer", "vector", "strength", "ref_rms"}]: added to the residual stream after that layer
 *              (`ResidualWrite`); the decoder families
 * The family it changes is the config's `model_type` (`LmFamily.builtin`). */
final case class Patch(eos: Option[Set[Int]], addEos: Set[Int], logitScale: Option[Float],
    softcap: Option[Float] = None, bias: Map[Int, Float] = Map.empty, layerScale: Map[Int, Float] = Map.empty,
    writes: Vector[ResidualWrite] = Vector.empty):
  def isEmpty: Boolean = eos.isEmpty && addEos.isEmpty && logitScale.isEmpty && softcap.isEmpty && bias.isEmpty && layerScale.isEmpty &&
    writes.isEmpty
  /** whether the logits are changed (else the model is the family's own) */
  def changesLogits: Boolean = logitScale.isDefined || softcap.isDefined || bias.nonEmpty

object Patch:
  def parse(j: Json): Patch =
    def ints(k: String) = j.field(k).map(_.list.map(_.int).toSet)
    val scale = j.field("logit_scale").map(_.double.toFloat)
    require(scale.forall(s => s > 0f && s.isFinite), "logit_scale is a number above 0")
    val cap = j.field("logit_softcap").map(_.double.toFloat)
    require(cap.forall(c => c > 0f && c.isFinite), "logit_softcap is a number above 0")
    val bias = j.field("token_bias").map(_.record.map((k, v) =>
      k.toIntOption.filter(_ >= 0).getOrElse(throw IllegalArgumentException(s"token_bias names token ids, not $k")) ->
        v.double.toFloat).toMap).getOrElse(Map.empty)
    val unknown = j.record.map(_._1).filterNot(
      Set("eos", "add_eos", "logit_scale", "logit_softcap", "token_bias", "layer_scale", "writes"))
    require(unknown.isEmpty, s"a patch says eos, add_eos, logit_scale, logit_softcap, token_bias, layer_scale, writes — not ${unknown.mkString(", ")}")
    val layers = j.field("layer_scale").map(_.record.map((k, v) =>
      k.toIntOption.filter(_ >= 0).getOrElse(throw IllegalArgumentException(s"layer_scale names layers (applications), not $k")) ->
        v.double.toFloat).toMap).getOrElse(Map.empty)
    Patch(ints("eos"), ints("add_eos").getOrElse(Set.empty), scale, cap, bias, layers, ResidualWrite.parse(j))

  /** the patch's changes to the logits `x` [.., vocab]: scale, then the soft cap (c·tanh(x/c) = 2c·σ(2x/c) − c), then the bias */
  def logits[R[_]](p: Patch, x: T)(using In[Tensor, R], In[Throws % ShapeError, R]): T ! R =
    val vocab = x.shape.dims.last.value.get.toInt
    for
      a <- p.logitScale.fold(pure(x): T ! R)(s => Tensor.scale[R](x, s))
      b <- p.softcap.fold(pure(a): T ! R) { c =>
        // tanh(u) = σ(2u) − σ(−2u); no op adds a constant, and `Add` wants equal types
        for
          s1 <- Tensor.scale[R](a, 2f / c)
          g1 <- Tensor.sigmoid[R](s1)
          t1 <- Tensor.scale[R](g1, c)
          s2 <- Tensor.scale[R](a, -2f / c)
          g2 <- Tensor.sigmoid[R](s2)
          t2 <- Tensor.scale[R](g2, -c)
          y <- Tensor.add[R](t1, t2)
        yield y }
      c <- if p.bias.isEmpty then pure(b) else
        val rows = x.shape.dims(x.shape.rank - 2).value.get.toInt
        val inside = p.bias.toVector.filter(_._1 < vocab).sortBy(_._1)
        // a few tokens: zeros updated at those places (a handful of small nodes); many: one constant row
        val row: T ! R =
          if inside.length <= 16 then
            for
              z <- Tensor.zeros[R](Ty(x.dtype, Shape(1, 1, vocab)))
              r <- inside.foldLeft(pure(z): T ! R) { (acc, tv) =>
                for
                  d <- acc
                  v <- Tensor.const[R](Shape(1, 1, 1), tv._2)
                  vc <- Tensor.cast[R](v, x.dtype)
                  n <- Tensor.sliceUpdate[R](d, vc, List(0, 0, tv._1))
                yield n }
            yield r
          else
            val data = Array.fill(vocab)(0f)
            inside.foreach((t, v) => data(t) = v)
            Tensor.const[R](Shape(1, 1, vocab), data*).flatMap(k => Tensor.cast[R](k, x.dtype))
        for
          kc <- row
          full <- if rows == 1 then pure(kc) else Tensor.concat[R](List.fill(rows)(kc), 1)
          y <- Tensor.add[R](b, full)
        yield y
    yield c

  /** `base` with the patch applied */
  def apply(base: LmFamily, p: Patch): LmFamily =
    if p.isEmpty then base
    else new LmFamily:
      def eos = p.eos.getOrElse(base.eos) ++ p.addEos
      override def loads(name: String) = base.loads(name)
      override def tier(dir: java.nio.file.Path) = base.tier(dir)
      def load[R[_]](cat: Catalog)(using In[Tensor, R], In[Throws % ShapeError, R]): Lm ! R =
        base.load[R](cat).map(inner => if p.changesLogits then Adjusted(inner, p) else inner)

/** an `Lm` whose logits the patch changes (`Patch.logits`); everything else is the inner model's */
final class Adjusted(val inner: Lm, patch: Patch) extends Lm:
  type State = inner.State
  private def scaled[R[_]](r: (T, inner.State))(using In[Tensor, R], In[Throws % ShapeError, R]): (T, State) ! R =
    Patch.logits[R](patch, r._1).map(_ -> r._2)
  def fresh[R[_]](capacity: Int, extra: List[T])(using In[Tensor, R], In[Throws % ShapeError, R]): State ! R =
    inner.fresh[R](capacity, extra)
  def step[R[_]](ids: T, st: State, extra: List[T])(using In[Tensor, R], In[Throws % ShapeError, R]): (T, State) ! R =
    inner.step[R](ids, st, extra).flatMap(scaled[R])
  def stepMany[R[_]](tokens: Vector[Int], sts: Vector[State])(
      using In[Tensor, R], In[Throws % ShapeError, R]): (T, Vector[State]) ! R =
    inner.stepMany[R](tokens, sts).flatMap(r => Patch.logits[R](patch, r._1).map(_ -> r._2))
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
