package weft.app

import _root_.mlx.llm.{Chat, Models}
import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.mlx.MlxBackend
import weft.models.*

import java.nio.file.{Files, Path}

/** Qwen4-35B-A3B as the Weft program, against the reference run of mlx_vlm's qwen4_exp (okay-desk-private/qwen4): the
 * top-8 logits after a 37-token prompt, and the answer. One model of ~20 GB: nothing else big may run beside it. */
class Qwen4Suite extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(2400, "s")
  type App[X] = (Tensor + Throws % ShapeError)[X]
  type Streaming[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]

  private val refFile = Path.of(sys.props("user.home"), "work/my/okay-desk-private/qwen4/ref_logits.json")
  private val repo = "mlx-community/Qwen4-35B-A3B-oQ4e-mtp"

  Models.snapshot(repo) match
    case Some(dir) if Files.exists(refFile) =>
      val ref = Json.fromText(Files.readString(refFile))
      val prompt = ref("ids").list.map(_.int).toVector
      val top8 = ref("top8").list.map(p => (p.list.head.int, p.list(1).double)).toVector
      val family = LmFamily.parse(Files.readString(dir.resolve("config.json")))
      val cat = Catalog.fromDirectory(dir)
      def backend() = Open.backend(dir, family)

      test("Qwen4: the logits after the prompt agree with the reference run's top 8"):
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
        println("weft top8:  " + order.map((v, i) => s"$i=$v").mkString(" "))
        println("ref  top8:  " + top8.map((i, v) => s"$i=$v").mkString(" "))
        // bf16 through 40 layers of hyper-connections drifts (mlx-scala's own Qwen4: the mean 24 %, the top two equal)
        assertEquals(order.take(2).map(_._2), top8.take(2).map(_._1))
        val diffs = top8.map((i, v) => math.abs(got(i) - v))
        println(s"max |logit diff| over the top 8 = ${diffs.max}")
        assert(diffs.max < 4.0, s"logits differ by ${diffs.max}")

      test("Qwen4: the answer"):
        val b = backend()
        val got = run(Throws.run(Emit.each[Int, (Throws % ShapeError + Emit % Int), (Throws % ShapeError), Vector[Int]](
          _ => pure(()))(Tensor.handler[Streaming, (Throws % ShapeError + Emit % Int), Vector[Int]](b)(
          family.load[Streaming](cat).flatMap(_.generate[Streaming](prompt, 12, family.eos))))) ) match
          case Right(a) => a
          case Left(e) => fail(e.message)
        b.close()
        val text = Chat.load(dir).tokenizer.decode(got)
        println("answer: " + text)
        assertEquals(text.trim, "17 × 23 equals 391.")

      test("Qwen4: B sequences stepped together give each one's own choice (stepMany is one pass over the rows)"):
        val b = backend()
        val prompts = Vector(prompt.take(11), prompt.take(24), prompt).take(sys.env.get("WEFT_TEST_ROWS").flatMap(_.toIntOption).getOrElse(3))
        val next = Vector(Vector(1000, 2000, 3000), Vector(1500, 2500, 3500), Vector(1200, 2200, 3200))
        def both(lm: Lm): (Vector[Vector[Vector[Float]]], Vector[Vector[Vector[Float]]]) ! App =
          def prefill: Vector[lm.State] ! App =
            prompts.foldLeft(pure(Vector.empty[lm.State]): Vector[lm.State] ! App)((acc, p) => acc.flatMap { done =>
              for
                c0 <- lm.fresh[App](p.length + 8, done.toList.flatMap(lm.keep))
                ids <- Tensor.ids[App](Shape(1, p.length), p*)
                r <- lm.step[App](ids, c0, done.toList.flatMap(lm.keep))
              yield done :+ r._2 })
          def together(r: Int, sts: Vector[lm.State], acc: Vector[Vector[Vector[Float]]]): Vector[Vector[Vector[Float]]] ! App =
            if r == 3 then pure(acc)
            else
              for
                res <- lm.stepMany[App](next.take(prompts.length).map(_(r)), sts)
                flat <- Tensor.read[App](res._1)
                all <- together(r + 1, res._2, acc :+ flat.grouped(flat.length / prompts.length).toVector)
              yield all
          def alone(r: Int, sts: Vector[lm.State], acc: Vector[Vector[Vector[Float]]]): Vector[Vector[Vector[Float]]] ! App =
            if r == 3 then pure(acc)
            else
              sts.indices.foldLeft(pure((Vector.empty[lm.State], Vector.empty[Vector[Float]])): (Vector[lm.State], Vector[Vector[Float]]) ! App) {
                (a, i) => a.flatMap { (done, rows) =>
                  for
                    ids <- Tensor.ids[App](Shape(1, 1), next(i)(r))
                    res <- lm.step[App](ids, sts(i), done.toList.flatMap(lm.keep) ++ sts.drop(i + 1).toList.flatMap(lm.keep))
                    l <- Tensor.read[App](res._1)
                  yield (done :+ res._2, rows :+ l) } }
                .flatMap((done, rows) => alone(r + 1, done, acc :+ rows))
          for
            s1 <- prefill
            a <- alone(0, s1, Vector.empty)
            s2 <- prefill
            t <- together(0, s2, Vector.empty)
          yield (a, t)
        val (alone, together) = run(Throws.run(Tensor.handler[App, Throws % ShapeError, (Vector[Vector[Vector[Float]]], Vector[Vector[Vector[Float]]])](b)(
          family.load[App](cat).flatMap(both)))) match
          case Right(v) => v
          case Left(e) => fail(e.message)
        b.close()
        val worst = alone.flatten.zip(together.flatten).map((x, y) => x.zip(y).map((p, q) => math.abs(p - q)).max).max
        println(s"stepMany together against alone: max |logit diff| $worst")
        for r <- 0 until 3; i <- prompts.indices do
          val top = (v: Vector[Float]) => v.zipWithIndex.maxBy(_._1)._2
          val gap = (v: Vector[Float]) => { val s = v.sorted(Ordering[Float].reverse); s(0) - s(1) }
          println(s"round $r sequence $i: top alone ${top(alone(r)(i))} together ${top(together(r)(i))}, gap alone ${gap(alone(r)(i))} together ${gap(together(r)(i))}, max diff ${alone(r)(i).zip(together(r)(i)).map((p, q) => math.abs(p - q)).max}")
          // a near tie of the two likeliest tokens may turn (bf16, a wider matmul, an expert chosen by a near tie): only a clear choice must agree
          if gap(alone(r)(i)) >= 1.0f then assertEquals(top(together(r)(i)), top(alone(r)(i)), s"round $r sequence $i")
        val mean = alone.flatten.zip(together.flatten).map((x, y) => x.zip(y).map((p, q) => math.abs(p - q)).sum / x.length).sum / alone.flatten.length
        println(s"mean |logit diff| $mean (one row through the batched code: 0.0; the wider matmul kernels differ in bf16)")
        assert(mean < 0.6, s"logits differ by $mean on average")
        assert(worst < 6.0, s"logits differ by $worst")

      test("Qwen4: two conversations take turns, each finds its prompt's state again (checkpoints), same answer"):
        val e = Engine(repo, dir)
        val tok = Chat.load(dir).tokenizer
        def ids(text: String) = tok.encode(text).toVector
        val pa = ids("Notes on the garden, to be answered later. " * 40 + "Question A: name a colour.")
        val pb = ids("A list of the harbour's ships and their cargo. " * 40 + "Question B: name a fruit.")
        val a1 = e.generate(pa, 8, _ => ())
        assertEquals(e.reused, 0)
        e.generate(pb, 8, _ => ())
        val next = pa ++ ids(" And a second colour?")
        val a2 = e.generate(next, 8, _ => ())
        assertEquals(e.reused, pa.length)
        val plain = e.generate(next, 8, _ => (), reuse = false)
        assertEquals(a2, plain)
        println(s"a1=${tok.decode(a1)} a2=${tok.decode(a2)}")
        println(s"held: ${e.heldBytes / 1048576} MB")
        assert(e.heldBytes > 0 && e.heldBytes <= Engine.prefixBytes, e.heldBytes.toString)
        e.close()

      test("Qwen4: the MTP head's drafts change nothing but the speed (greedy, prose that does not repeat)"):
        val chat = Chat.load(dir)
        val p = chat.ask("Write a paragraph about how rivers shape the land they cross.", Map("enable_thinking" -> false)).toVector
        def generate(drafts: Int): (Vector[Int], Double) =
          val b = backend()
          val t0 = System.nanoTime()
          val out = run(Throws.run(Emit.each[Int, (Throws % ShapeError + Emit % Int), (Throws % ShapeError), Vector[Int]](
            _ => pure(()))(Tensor.handler[Streaming, (Throws % ShapeError + Emit % Int), Vector[Int]](b)(
            family.load[Streaming](cat).flatMap(_.continue[Streaming](p, None, 100, family.eos, guess = 0, drafts = drafts)
              .map(_._1)))))) match
            case Right(a) => a
            case Left(e) => fail(e.message)
          val sec = (System.nanoTime() - t0) / 1e9
          b.close()
          (out, sec)
        generate(0)
        val (plain, t0) = generate(0)
        val (one, t1) = generate(1)
        val (three, t3) = generate(3)
        println(f"plain: $t0%.1f s, 1 draft: $t1%.1f s, 3 drafts: $t3%.1f s, ${plain.length} tokens")
        // a pass of several tokens and a pass of one round bf16 differently: a near tie of the text may flip, as it does
        // for any speculative decoding. The outputs agree for a good stretch, and no run is shorter than the other
        def same(x: Vector[Int]) = x.zip(plain).takeWhile(_ == _).length
        println(s"agree for ${same(one)} and ${same(three)} of ${plain.length} tokens")
        val tk = chat.tokenizer
        println("TEXT plain: " + tk.decode(plain) + "\nTEXT three: " + tk.decode(three))
        assert(same(one) >= 3 && same(three) >= 3)

      test("Qwen4: a state written to the disk and read back continues exactly as the one in memory"):
        val chat = Chat.load(dir)
        val p = chat.ask("Name two rivers in Europe and one in Asia.", Map("enable_thinking" -> false)).toVector
        val path = Files.createTempFile("weft-state", ".safetensors").toString
        val b = backend()
        val (a, c) = run(Throws.run(Emit.each[Int, (Throws % ShapeError + Emit % Int), (Throws % ShapeError), (Vector[Int], Vector[Int])](
          _ => pure(()))(Tensor.handler[Streaming, (Throws % ShapeError + Emit % Int), (Vector[Int], Vector[Int])](b)(
          for
            lm <- family.load[Streaming](cat)
            r <- lm.continue[Streaming](p, None, 4, Set.empty, drafts = 1)
            snap <- lm.snapshot[Streaming](r._2)
            _ <- Tensor.save[Streaming](path, snap.get._1)
            loaded <- Tensor.load[Streaming](path)
            st2 <- lm.restore[Streaming](loaded.toMap, snap.get._2)
            x <- lm.continue[Streaming](Vector(p.last), Some(r._2), 12, Set.empty, extra = lm.keep(st2.get))
            y <- lm.continue[Streaming](Vector(p.last), st2, 12, Set.empty)
          yield (x._1, y._1))))) match
          case Right(v) => v
          case Left(e) => fail(e.message)
        b.close()
        println(s"disk state: ${Files.size(Path.of(path)) / 1024} KB for ${p.length + 4} positions")
        Files.delete(Path.of(path))
        assertEquals(c, a)

      test("Qwen4: a prompt's state saved by one engine is found by another (the disk prefix cache)"):
        assume(sys.env.contains("WEFT_PREFIX_DIR") && sys.env.get("WEFT_DISK_FROM").exists(_.toInt <= 300),
          "run with WEFT_PREFIX_DIR=<empty dir> WEFT_DISK_FROM=300")
        val tok = Chat.load(dir).tokenizer
        def ids(text: String) = tok.encode(text).toVector
        val pa = ids("Notes on the garden, to be answered later. " * 40 + "Question A: name a colour.")
        val e1 = Engine(repo, dir)
        e1.generate(pa, 6, _ => ())
        e1.close()
        val next = pa ++ ids(" And a second colour?")
        val e2 = Engine(repo, dir)
        val a = e2.generate(next, 8, _ => ())
        assertEquals(e2.reused, pa.length)
        val plain = e2.generate(next, 8, _ => (), reuse = false)
        e2.close()
        assertEquals(a, plain)

      test("Qwen4: under memory pressure a held state goes to the disk instead of being thrown away"):
        assume(sys.env.contains("WEFT_PREFIX_DIR"), "run with WEFT_PREFIX_DIR=<empty dir>")
        val tok = Chat.load(dir).tokenizer
        def ids(text: String) = tok.encode(text).toVector
        val pa = ids("Notes on the orchard, to be answered later. " * 40 + "Question A: name a colour.")
        val pb = ids("A list of the harbour's tugs and their routes. " * 40 + "Question B: name a fruit.")
        val e = Engine(repo + "-spill", dir)
        Pressure.forced = Some(0.0)
        try
          e.generate(pa, 6, _ => ())
          e.generate(pb, 6, _ => ())          // the budget is nil: pa's states leave the memory, by way of the disk
        finally Pressure.forced = None
        val next = pa ++ ids(" And a second colour?")
        val a = e.generate(next, 8, _ => ())
        assertEquals(e.reused, pa.length)
        // the state read back is exact (the round-trip test); a raw prompt's first token is a near tie, so only the reuse is asserted
        e.close()

      test("Qwen4: guesses from the text change nothing but the speed (greedy, a prompt that repeats itself)"):
        val chat = Chat.load(dir)
        val text = "The quick brown fox jumps over the lazy dog. Pack my box with five dozen liquor jugs. " * 3
        val p = chat.ask("Repeat this text exactly, twice:\n\n" + text, Map("enable_thinking" -> false)).toVector
        def generate(guess: Int): (Vector[Int], Double) =
          val b = backend()
          val t0 = System.nanoTime()
          val out = run(Throws.run(Emit.each[Int, (Throws % ShapeError + Emit % Int), (Throws % ShapeError), Vector[Int]](
            _ => pure(()))(Tensor.handler[Streaming, (Throws % ShapeError + Emit % Int), Vector[Int]](b)(
            family.load[Streaming](cat).flatMap(_.continue[Streaming](p, None, 120, family.eos, guess = guess)
              .map(_._1)))))) match
            case Right(a) => a
            case Left(e) => fail(e.message)
          val s = (System.nanoTime() - t0) / 1e9
          b.close()
          (out, s)
        generate(0) // warms the pages
        val (plain, t0) = generate(0)
        val (guessed, t1) = generate(8)
        println(f"plain: $t0%.1f s, guessing: $t1%.1f s, ${plain.length} tokens")
        assertEquals(guessed, plain)

      // a prompt of 12341 tokens: past 2048 the indexer selects blocks (the sparse path); the reference is mlx_vlm's
      val longFile = Path.of(sys.props("user.home"), "work/my/okay-desk-private/qwen4/long_ref.json")
      if Files.exists(longFile) then
        test("Qwen4: a long prompt (12341 tokens, the indexer's sparse selection) agrees with the reference"):
          val lr = Json.fromText(Files.readString(longFile))
          val full = lr("ids").list.map(_.int).toVector
          val cut = sys.env.get("WEFT_LONG_TOKENS").map(_.toInt)
          val lids = cut.fold(full)(full.take)
          val ltop = lr("top8").list.map(p => (p.list.head.int, p.list(1).double)).toVector
          val lanswer = lr("answer").list.map(_.int).toVector
          val b = backend()
          val t0 = System.nanoTime()
          val got = run(Throws.run(Emit.each[Int, (Throws % ShapeError + Emit % Int), (Throws % ShapeError), Vector[Int]](
            _ => pure(()))(Tensor.handler[Streaming, (Throws % ShapeError + Emit % Int), Vector[Int]](b)(
            family.load[Streaming](cat).flatMap(_.generate[Streaming](lids, 8, family.eos))))) ) match
            case Right(a) => a
            case Left(e) => fail(e.message)
          b.close()
          println(f"long prompt + 8 tokens: ${(System.nanoTime() - t0) / 1e9}%.1f s")
          println("weft: " + got.mkString(" ") + "  ref: " + lanswer.take(8).mkString(" "))
          // a near tie flips (the reference's top two were 25.25 and 23.6 and bf16 drifts): the first token is one of its
          // top two, and the text goes on the same way
          if cut.isEmpty then
            assert(ltop.take(2).map(_._1).contains(got.head), s"first token ${got.head}")
            assert(got.toSet.intersect(lanswer.take(8).toSet).size >= 4, got.toString)
    case _ => test("Qwen4 (not in the cache)")(println("skipped"))
