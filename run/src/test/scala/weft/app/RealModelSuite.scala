package weft.app

import _root_.mlx.{Mlx, Scope}
import _root_.mlx.llm.{Chat, Models}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.mlx.MlxBackend
import weft.models.*

import java.nio.file.Files

/** a real model on the real GPU: the Weft program of Qwen3 against mlx-scala's own Qwen3, same weights, same prompt */
class RealModelSuite extends munit.FunSuite:
  type App[X] = (Tensor + Throws % ShapeError)[X]
  val repo = "mlx-community/Qwen3-0.6B-4bit"
  val dir = Models.snapshot(repo)

  override def munitIgnore: Boolean = dir.isEmpty

  lazy val prompt: Vector[Int] = Chat.load(dir.get).ask("What is the capital of France? Answer in one word.").toVector

  def weftRun[A](p: weft.models.Qwen3 => A ! App, backend: MlxBackend): A =
    val cfg = Qwen3Config.parse(Files.readString(dir.get.resolve("config.json")))
    val cat = Catalog.fromDirectory(dir.get)
    run(Throws.run(Tensor.handler[App, Throws % ShapeError, A](backend)(
      Qwen3.load[App](cfg, cat).flatMap(p)))) match
      case Right(a) => a
      case Left(e) => fail(e.message)

  test("the logits of the prompt agree with mlx-scala's Qwen3"):
    given Scope = new Scope
    val ref = _root_.mlx.llm.Model.load(dir.get)
    val st = ref.newState()
    val expected = ref.logits(Mlx.ints(prompt.toArray, 1, prompt.length), st).eval().toFloats
    val backend = MlxBackend.fromDirectory(dir.get)
    val got = weftRun[Vector[Float]](m =>
      for
        cache <- m.newCache[App]()
        ids <- Tensor.ids[App](Shape(1, prompt.length), prompt*)
        r <- m.step[App](ids, cache)
        l <- Tensor.read[App](r._1)
      yield l, backend)
    assertEquals(got.length, expected.length)
    val diff = got.zip(expected).map((a, b) => math.abs(a - b)).max
    val top = got.indexOf(got.max)
    println(s"prompt of ${prompt.length} tokens: max |logit diff| = $diff, top token weft=$top " +
      s"mlx-scala=${expected.indexOf(expected.max)}")
    assertEquals(top, expected.indexOf(expected.max))
    assert(diff < 0.25f, s"max logit difference $diff")

  test("greedy generation: the same 40 tokens as mlx-scala's, and a sentence"):
    given Scope = new Scope
    val chat = Chat.load(dir.get)
    val ref = _root_.mlx.llm.Model.load(dir.get)
    val st = ref.newState()
    var logits = ref.logits(Mlx.ints(prompt.toArray, 1, prompt.length), st)
    val expected = Vector.newBuilder[Int]
    var i = 0
    while i < 40 do
      val t = Mlx.argmax(logits, -1).itemInt
      expected += t
      logits = ref.logits(Mlx.ints(Array(t), 1, 1), st)
      i += 1
    val backend = MlxBackend.fromDirectory(dir.get)
    type Streaming[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]
    val cfg = Qwen3Config.parse(Files.readString(dir.get.resolve("config.json")))
    val cat = Catalog.fromDirectory(dir.get)
    val sent = Vector.newBuilder[Int]
    val got = run(Throws.run(Emit.each[Int, (Throws % ShapeError + Emit % Int), (Throws % ShapeError), Vector[Int]](
      t => { sent += t; pure(()) })(Tensor.handler[Streaming, (Throws % ShapeError + Emit % Int), Vector[Int]](backend)(
      Qwen3.load[Streaming](cfg, cat).flatMap(_.generate[Streaming](prompt, 40, Set.empty)))))) match
      case Right(a) => a
      case Left(e) => fail(e.message)
    assertEquals(sent.result(), got)
    println("weft: " + chat.tokenizer.decode(got).replace("\n", "\\n"))
    assertEquals(got, expected.result())
