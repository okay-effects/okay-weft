package weft

/** the scalar types the core knows (SPEC §2); `U32` carries packed quantized weights */
enum DType:
  case F32, F16, BF16, I32, U32

/** the type of a tensor: its dtype and shape */
final case class Ty(dtype: DType, shape: Shape)

/** a tensor VALUE of a program: a node of the graph being built, with its type. Nothing is computed until a program
 * asks to read it (SPEC §4). */
final case class T(id: Int, ty: Ty):
  def shape: Shape = ty.shape
  def dtype: DType = ty.dtype

/** why a program was refused before anything ran */
final case class ShapeError(message: String)

/** a node of the graph: data, not code. The inputs are values of the program. */
enum Expr:
  case Const(data: Vector[Float], shape: Shape)                // F32
  case Ids(data: Vector[Int], shape: Shape)                    // I32: token ids
  case Zeros(ty: Ty)
  case Weight(name: String, ty: Ty)                            // a tensor of the model's files, by name
  /** a norm weight as Qwen4 has it: 1 + w in float32, made once from the file's `ty` (a weight: never swept) */
  case CentredWeight(name: String, ty: Ty)
  /** rows `from` until `to` (axis 0) of a tensor of the files — a fused projection's part (Phi-3's qkv and gate-up); `full`
   * is the type the file holds. Made once, like a weight (not swept) */
  case WeightRows(name: String, full: Ty, from: Int, to: Int)
  /** the tensors `names` of the files, each of type `one`, stacked along a new axis 0: [E, ..one] — the experts of a layer
   * the files keep apart (`experts.0.gate_proj`, …). Made once, like a weight (not swept) */
  case WeightStack(names: Vector[String], one: Ty)
  case Add(a: T, b: T)
  case Mul(a: T, b: T)
  case Silu(x: T)
  /** the tanh approximation of GELU (Gemma's activation): x · σ(2√(2/π)(x + 0.044715x³)) */
  case GeluApprox(x: T)
  case Relu(x: T)
  case Softmax(x: T)                                           // over the last axis
  case RmsNorm(x: T, weight: T, eps: Float)                    // over the last axis; weight: [D]
  case MatMul(a: T, b: T)                                      // [.., M, K] . [.., K, N]
  case QMatMul(x: T, w: T, scales: T, biases: T, group: Int, bits: Int)   // x [.., K] . w^T, w packed [N, K*bits/32]
  case Embed(ids: T, w: T, scales: T, biases: T, group: Int, bits: Int)   // rows of a quantized table, dequantized
  case Reshape(x: T, shape: Shape)
  case Transpose(x: T, perm: List[Int])
  case Slice(x: T, start: List[Int], stop: List[Int])
  case SliceUpdate(dst: T, update: T, start: List[Int])        // dst with `update` written at `start`: a new value
  case Concat(xs: List[T], axis: Int)                          // along `axis`; all else equal
  case Sigmoid(x: T)
  /** x times a constant, the constant taken at x's type (as a Python float is to MLX) */
  case Scale(x: T, by: Float)
  case Cast(x: T, to: DType)                                   // values converted; the reference keeps its doubles
  /** depthwise, valid: x [1, L, C], w [C, K, 1] -> [1, L-(K-1)*dilation, C] (a causal convolution over a left context;
   * taps `dilation` positions apart) */
  case Conv1d(x: T, w: T, dilation: Int = 1)
  /** sign(x) * sqrt(max(|x|, floor)): a signed square root that is never zero off zero (0 stays 0) */
  case SignedSqrt(x: T, floor: Float)
  /** ROWS OF A QUANTIZED TABLE THAT STAYS ON ITS TIER (the disk): the table `table` is `shards` pieces of `shardRows`
   * rows (`table.s.weight|scales|biases`); `idx` (I32) names rows of the whole; each row of `width` values, dequantized
   * (affine, `group`, `bits`), comes back as bf16 [idx.., width]. Only the named rows are read: the table is never
   * loaded. The tier is the backend's (a `RowSource`) */
  case QRows(table: String, idx: T, width: Int, group: Int, bits: Int, shardRows: Int)
  /** Gated DeltaNet's decay: exp(-exp(aLog) * softplus(a + dtBias)) in float32; aLog, dtBias [H], a [.., H] */
  case DecayGate(aLog: T, a: T, dtBias: T)
  /** x over its last axis divided by its root mean square (no weight) */
  case Normalize(x: T, eps: Float)
  /** silu(gate) * x computed in float32, the result of h's type (h gives the type only) */
  case SiluGate(h: T, gate: T, x: T)
  /** THE GATED DELTA RULE (Qwen3.5/3.6/4 linear attention), per value head: state <- state*g; kv = state.k;
   * state += k (x) (v - kv)*beta; y = state.q. q,k [1,n,Hk,Dk], v [1,n,Hv,Dv], g,beta [1,n,Hv], state [1,Hv,Dv,Dk] F32.
   * `DeltaRule` is y [1,n,Hv,Dv] (q's type); `DeltaState` the state after the last position (F32). One kernel gives both */
  case DeltaRule(q: T, k: T, v: T, g: T, beta: T, state: T)
  case DeltaState(q: T, k: T, v: T, g: T, beta: T, state: T)
  /** x / y, broadcast as `Mul` */
  case Div(a: T, b: T)
  case Sum(x: T, axis: Int, keep: Boolean)
  /** the `k` largest of the last axis: their indices (I32). The SET is exact; the ORDER is the backend's (the reference:
   * descending, a tie to the lower index first; MLX: argpartition's, as mlx_lm routes) — a program must not depend on it
   * but through floating-point summation order, which a mixture of experts does (bf16 noise, the same experts) */
  case TopK(x: T, k: Int)
  /** WHAT IS IN MEMORY (SPEC §15.1): [1, 1, E] F32, 1 + `alpha` for each expert of the stacked weight `experts` [E, ..]
   * that sits in a hot slot NOW, 1 for the rest. A program multiplies a router's gates by it before `TopK`, so a token
   * goes to a resident expert when it is nearly as good (the weights of the mixture are taken from the unleaned gates).
   * The reference and a backend without a hot tier have no resident set: all ones, the gates unchanged */
  case Resident(experts: T, alpha: Float)
  /** x [.., E] read at idx [.., k] along the last axis: [.., k] */
  case TakeAlong(x: T, idx: T)
  /** A MIXTURE OF EXPERTS' LAYER: for each token and each of its k experts, x · w[e]ᵀ over quantized expert weights
   * w [E, N, K*bits/32], scales and biases [E, N, K/group]. x [1, n, j, 1, K] with j = 1 (one input for all k) or j = k
   * (an input for each), idx [1, n, k] (I32) -> [1, n, k, 1, N] */
  case GatherQMatMul(x: T, w: T, scales: T, biases: T, idx: T, group: Int, bits: Int)
  /** x [1, H, n, D], rotate-half over the first `dims` dims (0: all D), the rest as they are. `freqs` (dims/2 numbers; empty:
   * base^(-2j/dims)) are the angle steps a position turns each pair by — Llama 3's scaled frequencies, Phi-3's
   * long-rope factors — and `mscale` multiplies the rotation (Phi-3's attention factor) */
  case Rope(x: T, offset: Int, base: Float, dims: Int = 0, scale: Float = 1f, freqs: Vector[Float] = Vector.empty,
      mscale: Float = 1f)
  case Attention(q: T, k: T, v: T, scale: Float, causal: Boolean)  // q [1,H,n,D], k,v [1,Hkv,T,D] (GQA)
  /** B ROWS, EACH ITS OWN POSITION (SPEC §16.2): RoPE of x [B, H, n, D] where row b begins at position `offsets(b)` */
  case RopeRows(x: T, offsets: List[Int], base: Float, dims: Int = 0)
  /** dst [B, Hkv, cap, D] with row b of src [B, Hkv, 1, D] written at position `pos(b)`: a new value */
  case WriteRows(dst: T, src: T, pos: List[Int])
  /** attention of B rows, each over its own length: q [B, H, 1, D], k and v [B, Hkv, cap, D]; row b reads the first
   * `lens(b)` positions of its keys and values (GQA) */
  case AttendRows(q: T, k: T, v: T, scale: Float, lens: List[Int])
  /** attention where the query at row i sees key j only when `mask` [1, 1, n, T] (F32) is above 0.5: the sparse selection's */
  case AttentionMask(q: T, k: T, v: T, scale: Float, mask: T)
  /** THE SPARSE SELECTION'S MASK: for each of n queries, which of `len` keys it sees, as 0/1 [1, 1, n, len]. picked [1, n, B]
   * (0/1) says which of the B blocks of `ratio` tokens a query selected; bounds [n, 3] (I32) its end (it sees tokens before
   * it), where its incomplete last block starts (always seen) and whether it selects (1) or sees all its past (0) */
  case BlockMask(picked: T, bounds: T, ratio: Int, len: Int)
  /** the entries of x at the positions `idx` (I32, a vector) along `axis`: the other axes as they are */
  case Take(x: T, idx: T, axis: Int)
  case ArgMax(x: T)                                            // over the last axis, I32
  /** a token drawn from softmax(x / temperature) over the last axis, among the topK likeliest (0: all) and of them the
   * smallest set reaching topP (1: all): I32. The draw is a function of `seed`, so a run is reproducible. Its meaning
   * is a DISTRIBUTION: the reference has no exact answer for temperature > 0 and a kernel is checked by frequencies */
  case Sample(x: T, temperature: Float, topK: Int, topP: Float, seed: Int)

object Expr:
  private def err(m: String) = Left(ShapeError(m))
  private def ints(s: Shape): Option[List[Int]] = s.concrete.map(_.map(_.toInt))
  private def isFloat(d: DType) = d == DType.F32 || d == DType.F16 || d == DType.BF16

  /** the type of a node, or why its inputs do not fit: the shape rules of the operations (checked at build time) */
  def infer(e: Expr): Either[ShapeError, Ty] = e match
    case Const(data, shape) =>
      shape.concrete match
        case Some(ds) if ds.product == data.length.toLong => Right(Ty(DType.F32, shape))
        case Some(_) => err(s"a constant of ${data.length} numbers is not of shape $shape")
        case None => err(s"a constant needs a concrete shape, not $shape")
    case Ids(data, shape) =>
      shape.concrete match
        case Some(ds) if ds.product == data.length.toLong => Right(Ty(DType.I32, shape))
        case _ => err(s"ids of ${data.length} numbers are not of shape $shape")
    case Zeros(ty) => Right(ty)
    case Weight(_, ty) => Right(ty)
    case WeightRows(_, full, from, to) =>
      full.shape.dims.headOption.flatMap(_.value) match
        case Some(rows) if 0 <= from && from < to && to <= rows => Right(Ty(full.dtype, Shape(Dim.lit(to - from) :: full.shape.dims.tail)))
        case _ => err(s"rows $from until $to of ${full.shape}")
    case WeightStack(names, one) =>
      if names.nonEmpty then Right(Ty(one.dtype, Shape(Dim.lit(names.length) :: one.shape.dims))) else err("a stack of no tensors")
    case CentredWeight(_, ty) => if isFloat(ty.dtype) then Right(Ty(DType.F32, ty.shape)) else err(s"centred weight of ${ty.dtype}")
    case Add(a, b) =>
      // a vector added to the last axis (a projection's bias) is the one broadcast the core knows
      if b.shape.rank == 1 && a.shape.rank >= 1 && a.shape.dims.last == b.shape.dims.head && a.dtype == b.dtype &&
          isFloat(a.dtype) then Right(a.ty)
      else same("add", a, b)
    case Mul(a, b) => broadcast("mul", a, b)
    case Div(a, b) => broadcast("div", a, b)
    case Sum(x, axis, keep) =>
      if axis >= 0 && axis < x.shape.rank && isFloat(x.dtype) then
        Right(Ty(x.dtype, Shape(if keep then x.shape.dims.updated(axis, Dim.lit(1)) else x.shape.dims.patch(axis, Nil, 1))))
      else err(s"sum of ${x.ty} over axis $axis")
    case Resident(experts, _) =>
      experts.shape.dims.headOption.flatMap(_.value) match
        case Some(e) if experts.shape.rank >= 2 => Right(Ty(DType.F32, Shape(Dim.lit(1), Dim.lit(1), Dim.lit(e.toInt))))
        case _ => err(s"resident:  is not a stack of experts")
    case TopK(x, k) =>
      x.shape.dims.lastOption.flatMap(_.value) match
        case Some(e) if k >= 1 && k <= e && isFloat(x.dtype) => Right(Ty(DType.I32, Shape(x.shape.dims.dropRight(1) :+ Dim.lit(k))))
        case _ => err(s"top $k of ${x.ty}")
    case TakeAlong(x, idx) =>
      if idx.dtype == DType.I32 && x.shape.rank == idx.shape.rank && x.shape.dims.dropRight(1) == idx.shape.dims.dropRight(1)
      then Right(Ty(x.dtype, idx.shape)) else err(s"take along: ${x.ty}, ${idx.ty}")
    case GatherQMatMul(x, w, s, b, idx, group, bits) =>
      (ints(x.shape), ints(w.shape), ints(s.shape), ints(b.shape), ints(idx.shape)) match
        case (Some(List(1, n, j, 1, k)), Some(List(e, nn, kp)), Some(List(e2, nn2, g)), Some(List(e3, nn3, g2)),
            Some(List(1, n2, topk)))
            if (j == 1 || j == topk) && w.dtype == DType.U32 && n == n2 && e == e2 && e == e3 && nn == nn2 && nn == nn3 && g == g2 &&
              kp * 32 / bits == k && g * group == k && idx.dtype == DType.I32 && isFloat(x.dtype) =>
          Right(Ty(x.dtype, Shape(1, n, topk, 1, nn)))
        case _ => err(s"gather qmatmul: x ${x.shape}, w ${w.shape}, scales ${s.shape}, idx ${idx.shape}")
    case Silu(x) => if isFloat(x.dtype) then Right(x.ty) else err(s"silu needs a float tensor, not ${x.dtype}")
    case GeluApprox(x) => if isFloat(x.dtype) then Right(x.ty) else err(s"gelu needs a float tensor, not ${x.dtype}")
    case Relu(x) => if isFloat(x.dtype) then Right(x.ty) else err(s"relu needs a float tensor, not ${x.dtype}")
    case Softmax(x) => if isFloat(x.dtype) && x.shape.rank >= 1 then Right(x.ty) else err(s"softmax of ${x.ty}")
    case RmsNorm(x, w, _) =>
      (x.shape.dims.lastOption, w.shape.dims) match
        case (Some(d1), List(d2)) if d1 == d2 && isFloat(x.dtype) => Right(x.ty)
        case _ => err(s"rmsnorm: ${x.shape} with weight ${w.shape}")
    case MatMul(a, b) =>
      val (da, db) = (a.shape.dims, b.shape.dims)
      if da.length < 2 || da.length != db.length || a.dtype != b.dtype || !isFloat(a.dtype) then
        err(s"matmul needs matrices of one float dtype and one rank, not ${a.ty} . ${b.ty}")
      else if da.dropRight(2) != db.dropRight(2) then err(s"matmul: batch dims of ${a.shape} and ${b.shape} differ")
      else if da.last != db(db.length - 2) then
        err(s"matmul: ${a.shape} . ${b.shape}: ${da.last} is not ${db(db.length - 2)}")
      else Right(Ty(a.dtype, Shape(da.dropRight(1) :+ db.last)))
    case QMatMul(x, w, s, b, group, bits) =>
      qCheck("qmatmul", w, s, b, group, bits).flatMap { (n, k) =>
        if x.shape.dims.lastOption.contains(k) && isFloat(x.dtype) then
          Right(Ty(x.dtype, Shape(x.shape.dims.dropRight(1) :+ n)))
        else err(s"qmatmul: ${x.shape} against weights of $k inputs") }
    case Embed(ids, w, s, b, group, bits) =>
      qCheck("embed", w, s, b, group, bits).flatMap { (n, k) =>
        if ids.dtype == DType.I32 then Right(Ty(s.dtype, Shape(ids.shape.dims :+ k))) else err("embed needs I32 ids") }
    case Reshape(x, shape) =>
      (ints(x.shape), ints(shape)) match
        case (Some(a), Some(b)) if a.product == b.product => Right(Ty(x.dtype, shape))
        case (Some(_), Some(_)) => err(s"reshape ${x.shape} to $shape: different sizes")
        case _ => if x.shape.dims.foldLeft(Dim.lit(1))(_ * _) == shape.dims.foldLeft(Dim.lit(1))(_ * _)
          then Right(Ty(x.dtype, shape)) else err(s"reshape ${x.shape} to $shape: not provably the same size")
    case Transpose(x, perm) =>
      if perm.sorted == List.range(0, x.shape.rank) then Right(Ty(x.dtype, Shape(perm.map(x.shape.dims))))
      else err(s"transpose ${x.shape} by $perm")
    case Slice(x, start, stop) =>
      ints(x.shape) match
        case Some(ds) if start.length == ds.length && stop.length == ds.length &&
            ds.indices.forall(i => 0 <= start(i) && start(i) <= stop(i) && stop(i) <= ds(i)) =>
          Right(Ty(x.dtype, Shape(ds.indices.map(i => Dim.lit((stop(i) - start(i)).toLong)): _*)))
        case _ => err(s"slice $start..$stop of ${x.shape}")
    case SliceUpdate(dst, up, start) =>
      (ints(dst.shape), ints(up.shape)) match
        case (Some(d), Some(u)) if d.length == u.length && start.length == d.length && dst.dtype == up.dtype &&
            d.indices.forall(i => 0 <= start(i) && start(i) + u(i) <= d(i)) => Right(dst.ty)
        case _ => err(s"slice-update of ${up.shape} at $start into ${dst.shape}")
    case Concat(xs, axis) =>
      xs.headOption match
        case None => err("concat of nothing")
        case Some(h) =>
          val r = h.shape.rank
          if axis < 0 || axis >= r || xs.exists(t => t.shape.rank != r || t.dtype != h.dtype) then
            err(s"concat on axis $axis of ${xs.map(_.ty).mkString(", ")}")
          else if xs.exists(t => t.shape.dims.indices.exists(i => i != axis && t.shape.dims(i) != h.shape.dims(i))) then
            err(s"concat: shapes ${xs.map(_.shape).mkString(", ")} differ off axis $axis")
          else Right(Ty(h.dtype, Shape(h.shape.dims.updated(axis, xs.map(_.shape.dims(axis)).reduce(_ + _)))))
    case Scale(x, _) => if isFloat(x.dtype) then Right(x.ty) else err(s"scale needs a float tensor, not ${x.dtype}")
    case Sigmoid(x) => if isFloat(x.dtype) then Right(x.ty) else err(s"sigmoid needs a float tensor, not ${x.dtype}")
    case Cast(x, to) => if isFloat(x.dtype) && isFloat(to) then Right(Ty(to, x.shape)) else err(s"cast ${x.dtype} to $to")
    case Conv1d(x, w, dil) =>
      (ints(x.shape), ints(w.shape)) match
        case (Some(List(b, l, c)), Some(List(c2, k, 1)))
            if c == c2 && dil >= 1 && (k - 1) * dil < l && isFloat(x.dtype) && w.dtype == x.dtype =>
          Right(Ty(x.dtype, Shape(b, l - (k - 1) * dil, c)))
        case _ => err(s"conv1d: x ${x.ty}, w ${w.ty}, dilation $dil")
    case SignedSqrt(x, floor) =>
      if isFloat(x.dtype) && floor > 0 then Right(x.ty) else err(s"signed sqrt of ${x.ty}, floor $floor")
    case QRows(_, idx, width, group, bits, shardRows) =>
      if idx.dtype == DType.I32 && width > 0 && group > 0 && width % group == 0 && width * bits % 32 == 0 && shardRows > 0
      then Right(Ty(DType.BF16, Shape(idx.shape.dims :+ Dim.lit(width.toLong))))
      else err(s"rows of a table: ${idx.ty}, width $width, group $group, $bits bits")
    case DecayGate(al, a, dt) =>
      (al.shape.dims, dt.shape.dims, a.shape.dims.lastOption) match
        case (List(h1), List(h2), Some(h3)) if h1 == h2 && h1 == h3 => Right(Ty(DType.F32, a.shape))
        case _ => err(s"decay gate: aLog ${al.shape}, a ${a.shape}, dt_bias ${dt.shape}")
    case Normalize(x, _) => if isFloat(x.dtype) && x.shape.rank >= 1 then Right(x.ty) else err(s"normalize of ${x.ty}")
    case SiluGate(h, g, x) =>
      if g.shape == x.shape && isFloat(h.dtype) && isFloat(g.dtype) && isFloat(x.dtype) then Right(Ty(h.dtype, x.shape))
      else err(s"silu gate: ${g.ty}, ${x.ty}")
    case DeltaRule(q, k, v, g, b, s) => delta("delta rule", q, k, v, g, b, s).map((y, _) => y)
    case DeltaState(q, k, v, g, b, s) => delta("delta state", q, k, v, g, b, s).map((_, st) => st)
    case Rope(x, _, _, dims, _, freqs, _) =>
      val rd = if dims == 0 then x.shape.dims.last.value.getOrElse(0L).toInt else dims
      if x.shape.rank == 4 && isFloat(x.dtype) && (dims == 0 || dims % 2 == 0 && x.shape.dims.last.value.exists(dims <= _)) &&
          (freqs.isEmpty || freqs.length * 2 == rd) then Right(x.ty) else err(s"rope needs [1, H, n, D], not ${x.shape}")
    case Attention(q, k, v, _, _) =>
      (ints(q.shape), ints(k.shape), ints(v.shape)) match
        case (Some(List(1, h, _, d)), Some(List(1, hk, t, d2)), Some(List(1, hv, t2, d3)))
            if hk == hv && t == t2 && d == d2 && d == d3 && h % hk == 0 && q.dtype == k.dtype && q.dtype == v.dtype =>
          Right(q.ty)
        case _ => err(s"attention: q ${q.shape}, k ${k.shape}, v ${v.shape}")
    case RopeRows(x, offs, _, dims) =>
      (ints(x.shape), x.dtype) match
        case (Some(List(b, _, _, d)), dt) if b == offs.length && isFloat(dt) && offs.forall(_ >= 0) &&
            (dims == 0 || dims % 2 == 0 && dims <= d) => Right(x.ty)
        case _ => err(s"rope rows: x ${x.ty} for offsets $offs")
    case WriteRows(dst, src, pos) =>
      (ints(dst.shape), ints(src.shape)) match
        case (Some(List(b, hk, cap, d)), Some(List(b2, hk2, 1, d2)))
            if b == b2 && hk == hk2 && d == d2 && b == pos.length && dst.dtype == src.dtype &&
              pos.forall(p => 0 <= p && p < cap) => Right(dst.ty)
        case _ => err(s"write rows: dst ${dst.ty}, src ${src.ty} at $pos")
    case AttendRows(q, k, v, _, lens) =>
      (ints(q.shape), ints(k.shape), ints(v.shape)) match
        case (Some(List(b, h, 1, d)), Some(List(b2, hk, t, d2)), Some(List(b3, hv, t2, d3)))
            if b == b2 && b == b3 && b == lens.length && hk == hv && t == t2 && d == d2 && d == d3 && h % hk == 0 &&
              q.dtype == k.dtype && q.dtype == v.dtype && lens.forall(l => 1 <= l && l <= t) => Right(q.ty)
        case _ => err(s"attend rows: q ${q.shape}, k ${k.shape}, v ${v.shape}, lengths $lens")
    case AttentionMask(q, k, v, _, mask) =>
      (ints(q.shape), ints(k.shape), ints(v.shape), ints(mask.shape)) match
        case (Some(List(1, h, n, d)), Some(List(1, hk, t, d2)), Some(List(1, hv, t2, d3)), Some(List(1, 1, n2, t3)))
            if hk == hv && t == t2 && t == t3 && n == n2 && d == d2 && d == d3 && h % hk == 0 && q.dtype == k.dtype &&
              q.dtype == v.dtype && mask.dtype == DType.F32 =>
          Right(q.ty)
        case _ => err(s"masked attention: q ${q.shape}, k ${k.shape}, v ${v.shape}, mask ${mask.ty}")
    case BlockMask(picked, bounds, ratio, len) =>
      (ints(picked.shape), ints(bounds.shape)) match
        case (Some(List(1, n, b)), Some(List(n2, 3))) if n == n2 && b * ratio <= len && picked.dtype == DType.F32 &&
            bounds.dtype == DType.I32 => Right(Ty(DType.F32, Shape(1, 1, n, len)))
        case _ => err(s"block mask: picked ${picked.ty}, bounds ${bounds.ty}, ratio $ratio, $len keys")
    case Take(x, idx, axis) =>
      if idx.dtype == DType.I32 && idx.shape.rank == 1 && axis >= 0 && axis < x.shape.rank then
        Right(Ty(x.dtype, Shape(x.shape.dims.updated(axis, idx.shape.dims.head))))
      else err(s"take of ${x.ty} by ${idx.ty} along axis $axis")
    case ArgMax(x) =>
      if x.shape.rank >= 1 then Right(Ty(DType.I32, Shape(x.shape.dims.dropRight(1)))) else err("argmax of a scalar")
    case Sample(x, _, _, _, _) =>
      if x.shape.rank >= 1 && isFloat(x.dtype) then Right(Ty(DType.I32, Shape(x.shape.dims.dropRight(1))))
      else err(s"sample of ${x.ty}")

  /** the delta rule's types: (y, state) */
  private def delta(op: String, q: T, k: T, v: T, g: T, b: T, s: T): Either[ShapeError, (Ty, Ty)] =
    (ints(q.shape), ints(k.shape), ints(v.shape), ints(g.shape), ints(b.shape), ints(s.shape)) match
      case (Some(List(b, n, hk, dk)), Some(List(b2, n2, hk2, dk2)), Some(List(b3, n3, hv, dv)), Some(List(b4, n4, hv2)),
          Some(List(b5, n5, hv3)), Some(List(b6, hv4, dv2, dk3)))
          if b == b2 && b == b3 && b == b4 && b == b5 && b == b6 && n == n2 && n == n3 && n == n4 && n == n5 && hk == hk2 && dk == dk2 && dk == dk3 && hv == hv2 && hv == hv3 &&
            hv == hv4 && dv == dv2 && hv % hk == 0 && s.dtype == DType.F32 && q.dtype == k.dtype && q.dtype == v.dtype &&
            isFloat(q.dtype) =>
        Right((Ty(q.dtype, v.shape), s.ty))
      case _ => err(s"$op: q ${q.shape}, k ${k.shape}, v ${v.shape}, g ${g.shape}, beta ${b.shape}, state ${s.ty}")

  /** an elementwise op with broadcasting: equal ranks, each dimension equal or 1 on either side; one float dtype */
  private def broadcast(op: String, a: T, b: T): Either[ShapeError, Ty] =
    val (da, db) = (a.shape.dims, b.shape.dims)
    def one(d: Dim) = d.value.contains(1L)
    if a.dtype != b.dtype || !isFloat(a.dtype) || da.length != db.length then err(s"$op: ${a.ty} and ${b.ty}")
    else if !da.zip(db).forall((x, y) => x == y || one(x) || one(y)) then err(s"$op: ${a.shape} and ${b.shape} do not broadcast")
    else Right(Ty(a.dtype, Shape(da.zip(db).map((x, y) => if one(x) then y else x))))

  private def same(op: String, a: T, b: T): Either[ShapeError, Ty] =
    if a.ty == b.ty then Right(a.ty) else err(s"$op: ${a.ty} and ${b.ty} differ")

  /** (N, K) of quantized weights `w` [N, K*bits/32] with scales and biases [N, K/group] */
  private def qCheck(op: String, w: T, s: T, b: T, group: Int, bits: Int): Either[ShapeError, (Dim, Dim)] =
    (ints(w.shape), ints(s.shape), ints(b.shape)) match
      case (Some(List(n, kp)), Some(List(n2, g)), Some(List(n3, g2)))
          if w.dtype == DType.U32 && n == n2 && n == n3 && g == g2 && kp * 32 / bits == g * group &&
            s.dtype == b.dtype && isFloat(s.dtype) =>
        Right((Dim.lit(n.toLong), Dim.lit(kp.toLong * 32 / bits)))
      case _ => err(s"$op: weights ${w.ty}, scales ${s.ty}, biases ${b.ty} (group $group, $bits bits)")

object Bytes:
  def of(d: DType): Int = d match
    case DType.F32 | DType.I32 | DType.U32 => 4
    case DType.F16 | DType.BF16 => 2

  /** the memory a tensor holds when it is made (its elements times their width); 0 for a shape not yet concrete */
  def tensor(t: T): Long = t.shape.concrete.fold(0L)(_.product) * of(t.dtype)
