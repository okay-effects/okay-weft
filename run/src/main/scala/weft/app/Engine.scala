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

  /** the tokens of the answer to `prompt`, each given to `onToken` as it is chosen */
  def generate(prompt: Vector[Int], max: Int, onToken: Int => Unit): Vector[Int] = synchronized {
    run(Throws.run(Emit.each[Int, Rest, Failing, Vector[Int]](t => { onToken(t); pure(()) })(
      Tensor.handler[Row, Rest, Vector[Int]](backend)(
        Decoder.load[Row](config, catalog).flatMap(_.generate[Row](prompt, max, stops)))))) match
      case Right(tokens) => tokens
      case Left(e) => throw new IllegalStateException(e.message)
  }

  def close(): Unit =
    backend.close()
    Mlx.clearCache()
