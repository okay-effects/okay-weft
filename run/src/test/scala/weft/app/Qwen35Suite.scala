package weft.app

import _root_.mlx.{Mlx, Scope}
import _root_.mlx.llm.{Chat, Models}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.mlx.MlxBackend
import weft.models.*

import java.nio.file.Files

/** Qwen3.5 (hybrid: Gated DeltaNet and full attention) as the Weft program, against mlx-scala's own Qwen35 on the same
 * weights and prompt: the logits of the prompt, and 40 greedy tokens */
class Qwen35Suite extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(600, "s")
  type App[X] = (Tensor + Throws % ShapeError)[X]
  type Streaming[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]

  for repo <- Seq("mlx-community/Qwen3.5-0.8B-MLX-4bit", "mlx-community/Qwen3.5-4B-MLX-4bit",
    "mlx-community/Qwen3.6-35B-A3B-4bit") do
    Models.snapshot(repo) match
      case None => test(s"$repo (not in the cache)")(println("skipped"))
      case Some(dir) =>
        lazy val prompt: Vector[Int] =
          Chat.load(dir).ask("What is the capital of France? Answer in one word.", Map("enable_thinking" -> false)).toVector
        val family = LmFamily.parse(Files.readString(dir.resolve("config.json")))
        val cat = Catalog.fromDirectory(dir)

        test(s"$repo: the logits of the prompt agree with mlx-scala's"):
          given Scope = new Scope
          val ref = _root_.mlx.llm.Model.load(dir)
          val st = ref.newState()
          val expected = ref.logits(Mlx.ints(prompt.toArray, 1, prompt.length), st).eval().toFloats
          val backend = MlxBackend.fromDirectory(dir)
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
          assertEquals(got.length, expected.length)
          val diff = got.zip(expected).map((a, b) => math.abs(a - b)).max
          println(s"$repo: ${prompt.length} prompt tokens, max |logit diff| = $diff")
          assertEquals(got.indexOf(got.max), expected.indexOf(expected.max))
          assert(diff < 0.25f, s"max logit difference $diff")

        test(s"$repo: the same 40 greedy tokens as mlx-scala's"):
          given Scope = new Scope
          val ref = _root_.mlx.llm.Model.load(dir)
          val st = ref.newState()
          var logits = ref.logits(Mlx.ints(prompt.toArray, 1, prompt.length), st)
          val expected = Vector.newBuilder[Int]
          var i = 0
          while i < 40 do
            val t = Mlx.argmax(logits, -1).itemInt
            expected += t
            logits = ref.logits(Mlx.ints(Array(t), 1, 1), st)
            i += 1
          val backend = MlxBackend.fromDirectory(dir)
          val got = run(Throws.run(Emit.each[Int, (Throws % ShapeError + Emit % Int), (Throws % ShapeError), Vector[Int]](
            _ => pure(()))(Tensor.handler[Streaming, (Throws % ShapeError + Emit % Int), Vector[Int]](backend)(
            family.load[Streaming](cat).flatMap(_.generate[Streaming](prompt, 40, Set.empty)))))) match
            case Right(a) => a
            case Left(e) => fail(e.message)
          backend.close()
          println(s"$repo: " + Chat.load(dir).tokenizer.decode(got).replace("\n", "\\n"))
          assertEquals(got, expected.result())
