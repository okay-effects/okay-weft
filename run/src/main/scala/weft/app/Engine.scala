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
final class Engine(val name: String, val dir: Path):
  val chat: Chat = Chat.load(dir)
  val config: DecoderConfig = DecoderConfig.parse(Files.readString(dir.resolve("config.json")))
  private val catalog = Catalog.fromDirectory(dir)
  private val backend = MlxBackend.fromDirectory(dir)

  type Row[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]
  type Rest[X] = (Throws % ShapeError + Emit % Int)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  def stops: Set[Int] = chat.stops ++ config.eos

  /** what the last answer left in the cache: the tokens it holds positions for, and the cache (values of `backend`) */
  private var kept: Option[(Vector[Int], KvState)] = None
  /** how many prompt tokens the last call took from the cache instead of computing (a measure, for tests) */
  var reused = 0

  /** the tokens of the answer to `prompt`, each given to `onToken` as it is chosen. A prompt that begins with the
   * text of the last call (a conversation's next turn) feeds only what is new: the cache is a value, cut back to the
   * common prefix by its length (positions past it are written over). In memory, one conversation. `reuse = false`
   * computes the whole prompt: logits are bf16, and a prefix computed in one pass and one taken from the cache differ in
   * the last bits, enough to turn a near tie of a draw — a run that must reproduce does not reuse. */
  def generate(prompt: Vector[Int], max: Int, onToken: Int => Unit, sampling: Sampling = Sampling.greedy,
      reuse: Boolean = true): Vector[Int] = synchronized {
    val common = if !reuse then 0 else kept.fold(0)((h, _) => h.zip(prompt).takeWhile(_ == _).length).min(prompt.length - 1)
    val from = kept.filter(_ => common > 0).map((_, st) => st.copy(len = common))
    reused = common
    run(Throws.run(Emit.each[Int, Rest, Failing, (Vector[Int], KvState)](t => { onToken(t); pure(()) })(
      Tensor.handler[Row, Rest, (Vector[Int], KvState)](backend)(
        Decoder.load[Row](config, catalog).flatMap(_.continue[Row](prompt.drop(common), from, max, stops, sampling)))))) match
      case Right((tokens, st)) =>
        kept = Some(((prompt ++ tokens).take(st.len), st))
        tokens
      case Left(e) =>
        kept = None
        throw new IllegalStateException(e.message)
  }

  def close(): Unit =
    backend.close()
    Mlx.clearCache()
