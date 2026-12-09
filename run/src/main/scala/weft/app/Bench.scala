package weft.app

import _root_.mlx.{Mlx, Scope}
import _root_.mlx.llm.{Chat, Model}
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.mlx.MlxBackend
import weft.models.*

import java.nio.file.Files

/** decode speed of the Weft program against mlx-scala's own Qwen3, one synchronous loop each (a token read every
 * step), alternated, the same prompt and weights: `weft bench <model> [tokens] [rounds]` */
object Bench:
  import Main.{Failing, Rest, Row, resolve}

  def weftDecode(dir: java.nio.file.Path, prompt: Vector[Int], n: Int): (Double, Double) =
    val cfg = LmFamily.parse(Files.readString(dir.resolve("config.json")))
    val cat = Catalog.fromDirectory(dir)
    val backend = Open.backend(dir, cfg)
    var first = 0L
    var last = 0L
    var count = 0
    val t0 = System.nanoTime()
    run(Throws.run(Emit.each[Int, Rest, Failing, Vector[Int]] { _ =>
      last = System.nanoTime(); count += 1
      if first == 0L then first = last
      pure(())
    }(Tensor.handler[Row, Rest, Vector[Int]](backend)(
      cfg.load[Row](cat).flatMap(_.continue[Row](prompt, None, n, Set.empty, guess = Engine.guesses, drafts = Engine.drafts).map(_._1)))))).left.foreach(e => sys.error(e.message))
    backend.close()
    ((first - t0) / 1e6, (count - 1) / ((last - first) / 1e9))

  def mlxDecode(dir: java.nio.file.Path, prompt: Vector[Int], n: Int): (Double, Double) =
    given Scope = new Scope
    val m = Model.load(dir)
    val st = m.newState()
    val t0 = System.nanoTime()
    var logits = m.logits(Mlx.ints(prompt.toArray, 1, prompt.length), st)
    var t = Mlx.argmax(logits, -1).itemInt
    val first = System.nanoTime()
    var i = 1
    while i < n do
      logits = m.logits(Mlx.ints(Array(t), 1, 1), st)
      t = Mlx.argmax(logits, -1).itemInt
      i += 1
    val end = System.nanoTime()
    st.close()
    m.close()
    ((first - t0) / 1e6, (n - 1) / ((end - first) / 1e9))

  def median(xs: Seq[Double]): Double = xs.sorted.apply(xs.length / 2)

  def main(args: Array[String]): Unit =
    val dir = resolve(args(0))
    val n = args.lift(1).map(_.toInt).getOrElse(200)
    val rounds = args.lift(2).map(_.toInt).getOrElse(3)
    // a fourth argument: that many extra words of context before the question (long-context decode)
    val filler = args.lift(3).map(_.toInt).getOrElse(0)
    val context = Seq.tabulate(filler)(i => s"word${i % 97}").mkString(" ")
    val prompt = Chat.load(dir).ask(context + "\nWrite a long story about a lighthouse keeper.").toVector
    println(s"prompt of ${prompt.length} tokens")
    val rows = (1 to rounds).map { r =>
      val w = weftDecode(dir, prompt, n)
      val m = mlxDecode(dir, prompt, n)
      println(f"round $r: weft first token ${w._1}%.0f ms, decode ${w._2}%.1f tok/s | mlx-scala first token ${m._1}%.0f ms (load included), decode ${m._2}%.1f tok/s")
      (w, m)
    }
    println(f"${dir.getParent.getParent.getFileName}: $n tokens, median of $rounds: weft ${median(rows.map(_._1._2))}%.1f tok/s, " +
      f"mlx-scala ${median(rows.map(_._2._2))}%.1f tok/s, weft/mlx-scala = ${median(rows.map(_._1._2)) / median(rows.map(_._2._2))}%.3f")

/** the cost of the effect machinery alone: the same program on a backend that does nothing */
object NullBench:
  import Main.{Failing, Rest, Row, resolve}
  final class Null extends Backend:
    private var n = 0
    val kinds = scala.collection.mutable.Map.empty[String, Int]
    def node(e: Expr, ty: Ty): T = { n += 1; kinds(e.productPrefix) = kinds.getOrElse(e.productPrefix, 0) + 1; T(n, ty) }
    def read(t: T): Vector[Float] = Vector(0f)
    def readInts(t: T): Vector[Int] = Vector(1)
    def sweep(keep: List[T]): Unit = ()
    def count: Int = n
  def main(args: Array[String]): Unit =
    val dir = resolve(args(0))
    val tokens = args.lift(1).map(_.toInt).getOrElse(200)
    val cfg = LmFamily.parse(Files.readString(dir.resolve("config.json")))
    val cat = Catalog.fromDirectory(dir)
    val prompt = Vector(1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
    for round <- 1 to 4 do
      val b = Null()
      val t0 = System.nanoTime()
      run(Throws.run(Emit.each[Int, Rest, Failing, Vector[Int]](_ => pure(()))(
        Tensor.handler[Row, Rest, Vector[Int]](b)(
          cfg.load[Row](cat).flatMap(_.generate[Row](prompt, tokens, Set.empty)))))).left.foreach(e => sys.error(e.message))
      val s = (System.nanoTime() - t0) / 1e9
      if round == 4 then println(b.kinds.toList.sortBy(-_._2).map((k, v) => s"$k ${v / tokens}").mkString("per token: ", ", ", ""))
      println(f"round $round: $tokens tokens, ${b.count} nodes, $s%.2f s: ${s / tokens * 1000}%.2f ms and ${b.count / tokens} nodes a token, ${b.count / s / 1e6}%.2f M nodes/s")
