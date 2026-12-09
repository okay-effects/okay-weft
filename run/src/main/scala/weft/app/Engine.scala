package weft.app

import _root_.mlx.Mlx
import _root_.mlx.llm.Chat
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.mlx.MlxBackend
import weft.models.*

import java.nio.file.{Files, Path}

/** A MODEL LOADED FOR USE: its files on the MLX backend, its chat template. Generation is the Weft program of
 * `Decoder`; this is the host that builds the backend and chooses the handlers (SPEC §3.3). One generation at a time:
 * MLX's stream is one, and the backend is one resource. */
final class Engine(val name: String, val dir: Path, val adapter: Option[Path] = None) extends Generator:
  val chat: Chat = Chat.load(dir)
  val family: LmFamily = LmFamily.parse(Files.readString(dir.resolve("config.json")))
  private val catalog = adapter.fold(Catalog.fromDirectory(dir))(a => Catalog.withAdapter(Catalog.fromDirectory(dir), a))
  private val backend = Open.backend(dir, family, adapter)
  /** long prompts' states on the disk (`DiskPrefixes`); None when WEFT_PREFIX_DISK_GB=0 */
  private val disk: Option[DiskPrefixes] = DiskPrefixes.forModel(name)
  private var lmSeen: Option[Lm] = None

  type Row[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]
  type Rest[X] = (Throws % ShapeError + Emit % Int)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  def stops: Set[Int] = chat.stops ++ family.eos

  /** the conversations the engine can continue: a prefix of text and the state after exactly it (values of `backend`),
   * the tensors that state holds (a sweep must keep them while another conversation runs). Newest last; the oldest go
   * first when the tokens held pass `Engine.prefixTokens` */
  private[app] final case class Entry(tokens: Vector[Int], state: Any, held: List[T])
  private var entries = Vector.empty[Entry]
  /** how many prompt tokens the last call took from the cache instead of computing (a measure, for tests) */
  var reused = 0

  /** the memory the conversations held take (tensors two of them share are counted once) */
  def heldBytes: Long = Engine.bytesOf(entries.flatMap(_.held))

  private def remember(added: Vector[Entry]): Unit =
    // an old entry that is a proper prefix of the new prompt's checkpoint (or, without one, of the new text) is
    // superseded: whatever it could serve, the new one serves; then the oldest go while over the budget
    val newest = added.head.tokens
    val all = entries.filterNot(e => e.tokens.length < newest.length && newest.startsWith(e.tokens)) ++ added
    var kept = all
    // the budget shrinks when the machine's memory is short (Pressure): the held states are the first to give it back
    val budget = (Engine.prefixBytes * Pressure.share()).toLong
    while kept.length > 1 &&
      (kept.map(_.tokens.length).sum > Engine.prefixTokens || Engine.bytesOf(kept.flatMap(_.held)) > budget) do
      kept = kept.tail
    // what leaves the memory goes to the disk first (when the model can snapshot it): paging it out would cost more
    // than reading it back, and computing it again more still. Entries the new ones supersede are not kept: they serve nothing
    all.filterNot(kept.contains).foreach(e => persist(e, Engine.spillFrom))
    entries = kept

  /** the tokens of the answer to `prompt`, each given to `onToken` as it is chosen. A prompt that begins with the
   * text of the last call (a conversation's next turn) feeds only what is new: the cache is a value, cut back to the
   * common prefix by its length (positions past it are written over). In memory, several conversations (LRU by tokens). `reuse = false`
   * computes the whole prompt: logits are bf16, and a prefix computed in one pass and one taken from the cache differ in
   * the last bits, enough to turn a near tie of a draw — a run that must reproduce does not reuse. */
  def generate(prompt: Vector[Int], max: Int, onToken: Int => Unit, sampling: Sampling = Sampling.greedy,
      reuse: Boolean = true,
      constraint: () => Option[Constraint] = () => None): Vector[Int] = synchronized {
    val diskBest = if reuse then disk.flatMap(_.best(prompt)) else None
    try attempt(prompt, max, onToken, sampling, reuse, diskBest, constraint())
    catch
      case e: Exception if diskBest.isDefined =>
        // a saved state that does not load is dropped; the prompt is computed
        disk.foreach(d => diskBest.foreach(d.drop))
        entries = Vector.empty
        attempt(prompt, max, onToken, sampling, reuse, None, constraint())
  }

  private def attempt(prompt: Vector[Int], max: Int, onToken: Int => Unit, sampling: Sampling, reuse: Boolean,
      diskBest: Option[DiskPrefixes.Saved], constraint: Option[Constraint]): Vector[Int] = {
    // the conversations held: the one with the longest prefix the model's state can go back to (a recurrent state only
    // to where it is: a state kept at the end of a prompt serves its next turn)
    var usedPositions = 0
    var checkpoint: Option[Entry] = None
    def go(lm: Lm): (Vector[Int], Any, Int, List[T]) ! Row =
      val prefix = prompt.length - 1
      val from: Option[(lm.State, Int)] =
        if !reuse then None
        else entries.iterator.map(e => e -> e.tokens.zip(prompt).takeWhile(_ == _).length.min(prefix)).filter(_._2 > 0)
          .toVector.sortBy(-_._2).iterator.flatMap((e, c) => lm.cut(e.state.asInstanceOf[lm.State], c).map(_ -> c))
          .nextOption()
      lmSeen = Some(lm)
      // a state on the disk that goes further than any in memory is read back
      val fromDisk: Option[(lm.State, Int)] ! Row = diskBest.filter(_.tokens.length > from.fold(0)(_._2)) match
        case Some(d) =>
          for
            loaded <- Tensor.load[Row](d.tensors.toString)
            st <- lm.restore[Row](loaded.toMap, d.meta)
          yield st.map(_ -> d.tokens.length)
        case None => pure(from)
      fromDisk.flatMap { start =>
        val used = start.fold(0)(_._2)
        usedPositions = used
        val others = entries.flatMap(_.held).toList
        lm.continue[Row](prompt.drop(used), start.map(_._1), max, stops, sampling, history = prompt.take(used),
          guess = Engine.guesses, drafts = Engine.drafts, extra = others, constraint = constraint,
          checkpoint = s => if reuse && prompt.length > Engine.checkpointFrom then
            checkpoint = Some(Entry(prompt.take(lm.length(s)), s, lm.keep(s)))).map((tokens, st) =>
          (tokens, st: Any, lm.length(st), lm.keep(st))) }
    run(Throws.run(Emit.each[Int, Rest, Failing, (Vector[Int], Any, Int, List[T])](t => { onToken(t); pure(()) })(
      Tensor.handler[Row, Rest, (Vector[Int], Any, Int, List[T])](backend)(family.load[Row](catalog).flatMap(go))))) match
      case Right((tokens, st, len, held)) =>
        reused = usedPositions
        val last = Vector(Entry((prompt ++ tokens).take(len), st, held))
        remember(checkpoint.toVector ++ last)
        checkpoint.foreach(persist(_))
        tokens
      case Left(e) =>
        entries = Vector.empty
        throw new IllegalStateException(e.message)
  }

  /** a long prompt's checkpoint to the disk (after the answer is out: the tensors are still the backend's). A failure
   * here costs only the saved time */
  private def persist(e: Entry, from: Int = Engine.diskFrom): Unit =
    for d <- disk; lm <- lmSeen if e.tokens.length >= from && !d.has(e.tokens) do
      val path = d.pending(e.tokens)
      try
        val meta = run(Throws.run(Emit.each[Int, Rest, Failing, Option[Map[String, String]]](_ => pure(()))(
          Tensor.handler[Row, Rest, Option[Map[String, String]]](backend)(
            lm.snapshot[Row](e.state.asInstanceOf[lm.State]).flatMap {
              case Some((named, m)) => Tensor.save[Row](path.toString, named).map(_ => Some(m))
              case None => pure(None) })))) match
          case Right(m) => m
          case Left(_) => None
        meta match
          case Some(m) => d.commit(e.tokens, m)
          case None => d.discard(e.tokens)
      catch case _: Exception => d.discard(e.tokens)

  def close(): Unit =
    backend.close()
    Mlx.clearCache()

object Engine:
  /** only a prompt this long is worth the disk (WEFT_DISK_FROM, default 4096) */
  /** a held state of at least this many tokens is written to the disk when it leaves the memory (WEFT_SPILL_FROM, 256) */
  def spillFrom: Int = sys.env.get("WEFT_SPILL_FROM").flatMap(_.toIntOption).getOrElse(256)
  def diskFrom: Int = sys.env.get("WEFT_DISK_FROM").flatMap(_.toIntOption).getOrElse(4096)
  /** the most tokens a step guesses from the text itself (prompt lookup; greedy only): WEFT_GUESS, default 8, 0 = none */
  def guesses: Int = sys.env.get("WEFT_GUESS").flatMap(_.toIntOption).getOrElse(8)
  /** the most tokens of conversations the engine holds states for (WEFT_PREFIX_TOKENS, default 100000: Qwen4 holds
   * ~24 KB a token) */
  /** the memory the held states may take (`WEFT_PREFIX_GB`, default 6): a state's size is its tensors', so a long
   * conversation of a model with a big cache costs what it costs, not a count of tokens */
  def prefixBytes: Long = (sys.env.get("WEFT_PREFIX_GB").flatMap(_.toDoubleOption).getOrElse(6.0) * (1L << 30)).toLong
  private[app] def bytesOf(held: Iterable[weft.T]): Long = held.toVector.distinctBy(_.id).map(weft.Bytes.tensor).sum
  def prefixTokens: Int = sys.env.get("WEFT_PREFIX_TOKENS").flatMap(_.toIntOption).getOrElse(100000)
  /** a prompt longer than this leaves a state at its end (a checkpoint: the next turn of a conversation whose answer is
   * written differently the second time still finds its prompt); WEFT_CHECKPOINT_FROM */
  def checkpointFrom: Int = sys.env.get("WEFT_CHECKPOINT_FROM").flatMap(_.toIntOption).getOrElse(256)
  /** how many tokens the model's own head (MTP) guesses a step when the text offers none: WEFT_DRAFTS, default 1 (more guesses cost more than they win), 0 = none */
  def drafts: Int = sys.env.get("WEFT_DRAFTS").flatMap(_.toIntOption).getOrElse(1)
