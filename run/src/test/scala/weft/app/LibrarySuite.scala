package weft.app

import _root_.mlx.llm.Models
import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.mlx.MlxBackend
import weft.models.*

import java.nio.file.{Files, Path}

/** THE MODEL LIBRARY against an independent implementation: for every reference run in okay-weft-private/oracle
 * (`ref.py`, mlx_lm: the prompt's ids, the top-8 logits after it, 16 greedy tokens) whose model is in the HuggingFace
 * cache, the Weft program must give the same top two tokens, logits within bf16 noise, and the same greedy tokens
 * (the first 8: past that a near tie may turn on summation order). Models not downloaded are skipped silently. */
class LibrarySuite extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(600, "s")
  type App[X] = (Tensor + Throws % ShapeError)[X]
  type Streaming[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]

  private val oracle = Path.of(sys.props("user.home"), "work/my/okay-weft-private/oracle")
  private val refs =
    if Files.isDirectory(oracle) then Files.list(oracle).toArray.map(_.asInstanceOf[Path])
      .filter(p => p.getFileName.toString.startsWith("ref-") && p.toString.endsWith(".json")).sorted.toVector
    else Vector.empty

  for file <- refs do
    val ref = Json.fromText(Files.readString(file))
    val repo = ref("repo").string
    Models.snapshot(repo).foreach { dir =>
     val kind = Json.fromText(Files.readString(dir.resolve("config.json")))("model_type").string
     if !LmFamily.supported(kind) then test(s"$repo ($kind): not in the library yet".ignore)(())
     else
      val prompt = ref("ids").list.map(_.int).toVector
      val top8 = ref("top8").list.map(p => (p.list.head.int, p.list(1).double)).toVector
      val greedy = ref("greedy").list.map(_.int).toVector
      val family = LmFamily.parse(Files.readString(dir.resolve("config.json")))
      val cat = Catalog.fromDirectory(dir)
      def backend() = MlxBackend.fromDirectory(dir, family.loads, family.tier(dir))

      val tag = file.getFileName.toString.stripPrefix("ref-").stripSuffix(".json")
      test(s"$repo [$tag]: logits after the prompt agree with mlx_lm"):
        val b = backend()
        val got = run(Throws.run(Tensor.handler[App, Throws % ShapeError, Vector[Float]](b)(
          family.load[App](cat).flatMap(m =>
            for
              s <- m.fresh[App](prompt.length + 8)
              ids <- Tensor.ids[App](Shape(1, prompt.length), prompt*)
              r <- m.step[App](ids, s)
              l <- Tensor.read[App](r._1)
            yield l)))) match
          case Right(a) => a
          case Left(e) => fail(e.message)
        b.close()
        val order = got.zipWithIndex.sortBy(-_._1).take(8)
        val diffs = top8.map((i, v) => math.abs(got(i) - v))
        println(f"$repo: weft top3 ${order.take(3).map(_._2).mkString(",")} ref ${top8.take(3).map(_._1).mkString(",")}; " +
          f"max |logit diff| over the reference's top 8 = ${diffs.max}%.3f")
        assertEquals(order.take(2).map(_._2), top8.take(2).map(_._1))
        assert(diffs.max < 1.0, s"logits differ by ${diffs.max}")

      test(s"$repo [$tag]: greedy tokens equal mlx_lm's"):
        val b = backend()
        val got = run(Throws.run(Emit.each[Int, (Throws % ShapeError + Emit % Int), (Throws % ShapeError), Vector[Int]](
          _ => pure(()))(Tensor.handler[Streaming, (Throws % ShapeError + Emit % Int), Vector[Int]](b)(
          family.load[Streaming](cat).flatMap(_.generate[Streaming](prompt, 16, Set.empty))))) ) match
          case Right(a) => a
          case Left(e) => fail(e.message)
        b.close()
        assertEquals(got.take(8), greedy.take(8))
    }
