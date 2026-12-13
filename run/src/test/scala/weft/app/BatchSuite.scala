package weft.app

import _root_.mlx.llm.Models
import weft.models.{Batcher, Sampling}

import java.util.concurrent.{Callable, Executors}

/** Continuous batching on real models (SPEC §16): several requests at once through `BatchEngine` give the tokens each
 * would give alone (`Engine`, the whole prompt computed), and they did run together. On MLX a matmul of several rows
 * is another kernel than of one, so a near tie of two logits may turn the other way; the first tokens must agree (2: which sequences share a round depends on when the requests arrive), and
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
          agree.zip(expected).foreach((a, e) => assert(a >= math.min(2, e.length), s"only $a tokens agree: $got vs $expected"))

  /** CHUNKED PREFILL: a long prompt fed 64 tokens a round beside short requests; each answer is the one it gives alone */
  Models.snapshot("mlx-community/Qwen3-0.6B-4bit").foreach { dir =>
    val repo = "mlx-community/Qwen3-0.6B-4bit"
    test(s"$repo: a long prompt in chunks beside short requests"):
      val alone = Engine(repo, dir)
      val long = alone.chat.ask(("The sea is wide and the sky is high. " * 40) + "Say what this text is about in one line.",
        Map("enable_thinking" -> false)).toVector
      val prompts = long +: questions.map(q => alone.chat.ask(q, Map("enable_thinking" -> false)).toVector).toVector
      val expected = prompts.map(p => alone.generate(p, 32, _ => (), Sampling.greedy, reuse = false))
      alone.close()
      val batch = BatchEngine(repo, dir, chunk = 64)
      val pool = Executors.newFixedThreadPool(prompts.length)
      val got = prompts.map(p => pool.submit(new Callable[Vector[Int]]:
        def call(): Vector[Int] = batch.generate(p, 32, _ => ()))).map(_.get())
      batch.close()
      pool.shutdown()
      val agree = got.zip(expected).map((g, e) => g.zip(e).takeWhile(_ == _).length)
      println(s"long prompt ${long.length} tokens in chunks of 64; tokens equal to the single run: ${agree.mkString(", ")}")
      // the long prompt itself (chunked) gives its single-run answer; the short ones may turn at a near tie of a wider matmul
      assert(agree.head >= math.min(8, expected.head.length), s"the chunked prompt differs: $got vs $expected")
      agree.zip(expected).foreach((a, e) => assert(a >= math.min(2, e.length), s"only $a tokens agree: $got vs $expected"))
  }

  /** PREFIX REUSE: a second turn that begins with the first turn's prompt and answer feeds only what is new */
  for repo <- Seq("mlx-community/Qwen3-0.6B-4bit", "mlx-community/Qwen3.5-0.8B-MLX-4bit") do
    Models.snapshot(repo).foreach { dir =>
      test(s"$repo: a later turn reuses the state of the earlier one"):
        val alone = Engine(repo, dir)
        val first = alone.chat.ask("Name three primary colours.", Map("enable_thinking" -> false)).toVector
        val batch = BatchEngine(repo, dir)
        val a = batch.generate(first, 24, _ => ())
        val second = first ++ a ++ alone.chat.tokenizer.encode(" And then, which one is the warmest?").toVector
        val before = Batcher.reusedTokens.get
        val b = batch.generate(second, 24, _ => ())
        val reused = Batcher.reusedTokens.get - before
        val whole = batch.generate(second, 24, _ => (), reuse = false)
        batch.close()
        alone.close()
        println(s"$repo: second turn ${second.length} tokens, reused $reused; equal to a whole prompt: " +
          b.zip(whole).takeWhile(_ == _).length + " of " + whole.length)
        assert(reused >= first.length, s"only $reused tokens reused of at least ${first.length}")
        assert(b.zip(whole).takeWhile(_ == _).length >= math.min(4, whole.length))
    }

  /** PENALTIES: a row's counts (the batched choose) give the tokens of the single loop, which keeps its own counts */
  for repo <- Seq("mlx-community/Qwen3-0.6B-4bit", "mlx-community/Qwen3.5-0.8B-MLX-4bit") do
    Models.snapshot(repo).foreach { dir =>
      test(s"$repo: presence and frequency penalties give the batched answer of the single run"):
        val alone = Engine(repo, dir)
        val prompts = questions.take(3).map(q => alone.chat.ask(q, Map("enable_thinking" -> false)).toVector).toVector
        val s = Sampling(temperature = 0.7, seed = 11, presencePenalty = 1.5, frequencyPenalty = 0.5)
        val expected = prompts.map(p => alone.generate(p, 32, _ => (), s, reuse = false))
        alone.close()
        val batch = BatchEngine(repo, dir)
        val pool = Executors.newFixedThreadPool(prompts.length)
        val got = prompts.map(p => pool.submit(new Callable[Vector[Int]]:
          def call(): Vector[Int] = batch.generate(p, 32, _ => (), s, reuse = false))).map(_.get())
        batch.close(); pool.shutdown()
        val agree = got.zip(expected).map((g, e) => g.zip(e).takeWhile(_ == _).length)
        println(s"$repo penalties: tokens equal to the single run: ${agree.mkString(", ")}")
        agree.zip(expected).foreach((a, e) =>
          assert(a >= math.min(2, e.length), s"only $a tokens agree: $got vs $expected"))
    }

  /** GROWING KEY BUFFERS: a sequence is given room for its prompt and a little more, and the buffers grow as the answer
   * does; the tokens are those of a sequence given room for all of them at once (300 tokens: past 256, so one growth) */
  for repo <- Seq("mlx-community/Qwen3-0.6B-4bit", "mlx-community/Qwen3.5-0.8B-MLX-4bit") do
    Models.snapshot(repo).foreach { dir =>
      test(s"$repo: buffers that grow give the tokens of buffers given whole"):
        val alone = Engine(repo, dir)
        val essays = Seq("Write a long essay about rivers, deltas and the cities built on them.",
          "Write a long story about a lighthouse keeper and the sea.")
        val prompts = essays.map(q => alone.chat.ask(q, Map("enable_thinking" -> false)).toVector).toVector
        alone.close()
        def run(room: Int): Vector[Vector[Int]] =
          val batch = BatchEngine(repo, dir, headroom = room)
          val pool = Executors.newFixedThreadPool(prompts.length)
          val got = prompts.map(p => pool.submit(new Callable[Vector[Int]]:
            def call(): Vector[Int] = batch.generate(p, 300, _ => (), reuse = false))).map(_.get())
          batch.close(); pool.shutdown(); got
        val whole = run(4096)
        val grown = run(16)
        val agree = grown.zip(whole).map((g, w) => g.zip(w).takeWhile(_ == _).length)
        println(s"$repo: grown buffers equal to whole ones for ${agree.mkString(", ")} of ${whole.map(_.length).mkString(", ")} tokens")
        assert(whole.exists(_.length > 256), s"no answer passes the first 256 positions: ${whole.map(_.length)}")
        agree.zip(whole).foreach((a, w) => assert(a >= math.min(w.length, 24), s"differ at $a: $grown vs $whole"))
    }
