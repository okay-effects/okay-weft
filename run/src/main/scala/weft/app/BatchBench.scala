package weft.app

import java.util.concurrent.{Callable, Executors}

/** What batching gives (SPEC §16): B requests at once through `BatchEngine`, the same model, a long answer each; the
 * aggregate tokens a second for B = 1, 2, 4, 8, … and the memory roofline of each. `weft bench-batch <model>
 * [tokens] [B...]` */
object BatchBench:
  def main(args: Array[String]): Unit =
    val dir = Main.resolve(args(0))
    val n = args.lift(1).map(_.toInt).getOrElse(96)
    val widths = if args.length > 2 then args.drop(2).map(_.toInt).toVector else Vector(1, 2, 4, 8)
    val engine = BatchEngine(args(0), dir)
    val split = Roofline.split(dir)
    val peak = Roofline.peakGBs()
    def prompt(i: Int) = engine.chat.ask(s"Write a long story ($i) about a lighthouse keeper.",
      Map("enable_thinking" -> false)).toVector
    println(f"${args(0)}: one step of one sequence reads ${split.single / 1e9}%.2f GB" +
      peak.fold("")(p => f" (peak $p%.0f GB/s: wall ${p * 1e9 / split.single}%.0f tok/s)"))
    engine.generate(prompt(0), 16, _ => ())   // warm-up: kernels, caches
    var base = 0.0
    for b <- widths do
      val pool = Executors.newFixedThreadPool(b)
      val t0 = System.nanoTime()
      val jobs = (1 to b).map(i => pool.submit(new Callable[Int]:
        def call(): Int = engine.generate(prompt(i), n, _ => ()).length))
      val tokens = jobs.map(_.get()).sum
      val s = (System.nanoTime() - t0) / 1e9
      pool.shutdown()
      val rate = tokens / s
      if b == 1 then base = rate
      // a round steps all B together: rounds a second ≈ tokens a second ÷ B
      println(f"B=$b%2d: $tokens tokens in $s%.1f s = $rate%.1f tok/s aggregate (${rate / b}%.1f each, ${rate / base}%.2f× of B=1); " +
        Roofline.line(rate / b, split.together(b), peak))
    engine.close()
