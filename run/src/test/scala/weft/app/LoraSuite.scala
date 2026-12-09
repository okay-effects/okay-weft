package weft.app

import _root_.mlx.{Mlx, Scope}
import _root_.mlx.llm.{Adaptable, Chat, Lora, Models}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.models.*

import java.nio.file.{Files, Path}

/** A LoRA adapter on Weft's program against mlx-scala's own: the logits after a prompt with the same adapter put on
 * (the one okay-forge trained, `tax-writer`), and that the adapter changes the logits at all */
class LoraSuite extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(900, "s")
  type App[X] = (Tensor + Throws % ShapeError)[X]

  private val repo = "mlx-community/Qwen3-4B-4bit"
  private val adapter = Path.of(sys.props("user.home"), ".okay-mlx/adapters/tax-writer/mlx-community--Qwen3-4B-4bit.safetensors")

  Models.snapshot(repo) match
    case Some(dir) if Files.exists(adapter) =>
      val prompt = Chat.load(dir).ask("What is the capital of France? Answer in one word.", Map("enable_thinking" -> false)).toVector
      val family = LmFamily.parse(Files.readString(dir.resolve("config.json")))
      val base = Catalog.fromDirectory(dir)

      def weft(withAdapter: Boolean): Vector[Float] =
        val cat = if withAdapter then Catalog.withAdapter(base, adapter) else base
        val backend = Open.backend(dir, family, if withAdapter then Some(adapter) else None)
        val got = run(Throws.run(Tensor.handler[App, Throws % ShapeError, Vector[Float]](backend)(
          family.load[App](cat).flatMap(m =>
            for
              s <- m.fresh[App](prompt.length + 8)
              ids <- Tensor.ids[App](Shape(1, prompt.length), prompt*)
              r <- m.step[App](ids, s)
              l <- Tensor.read[App](r._1)
            yield l)))) match
          case Right(a) => a
          case Left(e) => fail(e.message)
        backend.close()
        got

      test("Qwen3-4B + tax-writer: the logits agree with mlx-scala's with the same adapter"):
        given Scope = new Scope
        val ref = _root_.mlx.llm.Model.load(dir)
        val own = Lora.attach(ref.asInstanceOf[Adaptable], adapter.toString)
        val expected = ref.logits(Mlx.ints(prompt.toArray, 1, prompt.length), ref.newState()).eval().toFloats.toVector
        own.close()
        val plain = weft(false)
        val got = weft(true)
        val diff = got.zip(expected).map((a, b) => math.abs(a - b)).max
        val moved = got.zip(plain).map((a, b) => math.abs(a - b)).max
        println(s"adapter: max |logit diff| to mlx-scala $diff; the adapter moves the logits by $moved")
        assert(moved > 0.1f, "the adapter changes nothing")
        assertEquals(got.indexOf(got.max), expected.indexOf(expected.max))
        assert(diff < 0.5f, s"max logit difference $diff")
    case _ => test("LoRA (model or adapter not here)")(println("skipped"))
