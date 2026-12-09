package weft.app

import _root_.mlx.llm.Models
import weft.models.Sampling

import java.util.concurrent.{Callable, Executors}

/** Continuous batching on real models (SPEC §16): several requests at once through `BatchEngine` give the tokens each
 * would give alone (`Engine`, the whole prompt computed), and they did run together. On MLX a matmul of several rows
 * is another kernel than of one, so a near tie of two logits may turn the other way; the first tokens must agree (4), and
 * how many agree is printed. */
class BatchSuite extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(900, "s")

  private val questions = Seq("What is the capital of France? Answer in one word.",
    "Name three primary colours.", "Write one sentence about the sea.", "What is 12 times 12?")

  for repo <- Seq("mlx-community/Qwen3-0.6B-4bit", "mlx-community/Qwen3.5-0.8B-MLX-4bit") do
    Models.snapshot(repo) match
      case None => test(s"$repo (not in the cache)")(println("skipped"))
      case Some(dir) =>
        test(s"$repo: ${questions.length} requests at once give each its own answer, and run together"):
          val alone = Engine(repo, dir)
          val prompts = questions.map(q => alone.chat.ask(q, Map("enable_thinking" -> false)).toVector).toVector
          val expected = prompts.map(p => alone.generate(p, 48, _ => (), Sampling.greedy, reuse = false))
          alone.close()
          val batch = BatchEngine(repo, dir)
          val pool = Executors.newFixedThreadPool(prompts.length)
          val futures = prompts.map(p => pool.submit(new Callable[Vector[Int]]:
            def call(): Vector[Int] = batch.generate(p, 48, _ => ())))
          val got = futures.map(_.get())
          val widest = batch.widest
          batch.close()
          pool.shutdown()
          val agree = got.zip(expected).map((g, e) => g.zip(e).takeWhile(_ == _).length)
          println(s"$repo: widest round $widest; tokens equal to the single run: ${agree.mkString(", ")} of " +
            expected.map(_.length).mkString(", "))
          assert(widest >= 2, s"the requests did not run together (widest $widest)")
          agree.zip(expected).foreach((a, e) => assert(a >= math.min(4, e.length), s"only $a tokens agree: $got vs $expected"))
