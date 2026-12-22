package weft.organs.bench

import _root_.mlx.{Arr, Dtype, Scope}
import _root_.mlx.Mlx.*
import _root_.mlx.llm.{Chat, Models, Qwen3}
import okay.effects.json.Json
import okay.scala3.*
import okay.scala3.std.*
import weft.*
import weft.app.Open
import weft.models.*

import java.nio.file.Files

/**
 * E2 (specs/organs.md §7): AN ENGINE'S RESULT BACK AS A TOKEN, OR AS A WRITE. The result (one of 24 single-token
 * names) stands in a slot of the context. By tokens the slot holds the name. By write it holds a blank, and the
 * residual of that one position gets, after layer L, a vector compiled for the name: the mean difference of the states
 * with the name and with the blank, over training sentences. Read back on other sentences.
 * `sbt 'organsBench/runMain weft.organs.bench.BackBench <repo>'`
 */
@main def BackBench(repo: String): Unit =
  type Loading[X] = (Tensor + Throws % ShapeError)[X]
  type Failing[X] = (Throws % ShapeError)[X]

  val dir = Models.snapshot(repo).getOrElse(sys.error(s"$repo is not in the cache"))
  val chat = Chat.load(dir)
  val tok = chat.tokenizer
  val names = Vector("Anna", "Boris", "Peter", "Maria", "John", "David", "Sarah", "Michael", "Laura", "James", "Emma",
    "Daniel", "Linda", "Robert", "Alice", "George", "Helen", "Kevin", "Nancy", "Oscar", "Paul", "Rachel", "Simon",
    "Victor").filter(n => tok.encode(" " + n).length == 1)
  val blank = " someone"
  require(tok.encode(blank).length == 1, "the blank is one token")

  /** a sentence around the slot, and what is asked after it */
  final case class Frame(before: String, after: String)
  val training = Vector(
    Frame("The lookup returned the name", ". The name returned was"),
    Frame("According to the records, the parent is", ". So the parent is"),
    Frame("Database result:", "\nThe result is the name"),
    Frame("The winner of the draw is", ". Congratulations to"),
    Frame("Our search found", ". We found"),
    Frame("The manager on duty is", ". Please ask for"))
  val test = Vector(
    Frame("The tool answered:", ". Repeating the answer:"),
    Frame("The only grandmother on file is", ". Her name is"),
    Frame("The system selected", ". The selected person is"),
    Frame("I asked the registry and it said", ". The registry said"),
    Frame("The author of the note was", ". The note was written by"),
    Frame("The next in the queue is", ". Now calling"))

  def ids(s: String): Vector[Int] = tok.encode(s).toVector

  val reader = Qwen3.load(dir)
  val layers = reader.config.layers
  /** the state after each layer at position `at` */
  def states(tokens: Vector[Int], at: Int): Vector[Array[Float]] =
    val got = Array.ofDim[Array[Float]](layers)
    reader.hook = new Qwen3.Hook:
      def after(i: Int, h: Arr)(using Scope): Arr =
        val d = h.dim(2)
        got(i) = astype(h, Dtype.Float32).toFloats.slice(at * d, (at + 1) * d)
        h
    val st = reader.newState()
    val s = new Scope
    try reader.logits(ints(tokens.toArray, 1, tokens.length)(using s), st)(using s).eval()
    finally { s.close(); st.close(); reader.hook = null }
    got.toVector

  // the vector of a name at every layer: with the name less with the blank, at the slot, over the training sentences
  val compiled: Map[String, Vector[Vector[Float]]] =
    val blanks = training.map(f => states(ids(f.before) ++ ids(blank), ids(f.before).length))
    names.map { n =>
      val diffs = training.zip(blanks).map { (f, b) =>
        val w = states(ids(f.before) ++ ids(" " + n), ids(f.before).length)
        w.zip(b).map((x, y) => x.indices.map(i => x(i) - y(i)).toVector) }
      n -> Vector.tabulate(layers)(l => diffs.map(_(l)).transpose.map(_.sum / training.size))
    }.toMap

  val text = Files.readString(dir.resolve("config.json"))
  val config = DecoderConfig.parse(text)
  val backend = Open.backend(dir, LmFamily.parse(text))
  val catalog = Catalog.fromDirectory(dir)
  def on[A](p: A ! Loading): A =
    run(Throws.run(Tensor.handler[Loading, Failing, A](backend)(p))).fold(e => sys.error(e.message), identity)
  def load(writes: Vector[ResidualWrite]): Decoder = on(Decoder.load[Loading](config.copy(writes = writes), catalog))
  val plain = load(Vector.empty)
  val nameIds = names.map(n => tok.encode(" " + n).head)

  /** which of the names is likeliest after the sentence, its slot fed by `slot` (a decoder and a token) */
  def answer(f: Frame, slot: Decoder, token: Int): Int =
    val (before, after) = (ids(f.before), ids(f.after))
    def fed(model: Decoder, tokens: Vector[Int], st: plain.State) =
      for
        t <- Tensor.ids[Loading](Shape(1, tokens.length), tokens*)
        r <- model.step[Loading](t, st)
      yield r
    on(
      for
        st0 <- plain.fresh[Loading](256)
        a <- fed(plain, before, st0)
        b <- fed(slot, Vector(token), a._2)
        c <- fed(plain, after, b._2)
        row <- Tensor.cast[Loading](c._1, DType.F32)
        all <- Tensor.read[Loading](row)
      yield nameIds.indices.maxBy(i => all(nameIds(i))))

  def right(slot: String => (Decoder, Int), frames: Vector[Frame]): Int =
    names.indices.map { i =>
      val (model, token) = slot(names(i))
      frames.count(f => answer(f, model, token) == i) }.sum
  val total = names.size * test.size
  val blankId = tok.encode(blank).head
  println(s"$repo: ${names.size} names, $layers layers, chance ${test.size} of $total")
  println(f"by tokens (the name in the slot)      right ${right(n => (plain, tok.encode(" " + n).head), test)}%3d of $total")
  println(f"nothing (the blank, no write)         right ${right(_ => (plain, blankId), test)}%3d of $total")
  // where and how strongly: chosen on the training sentences, with every fourth name
  val few = names.zipWithIndex.filter(_._2 % 4 == 0)
  val grid =
    for l <- (1 to 8).map(_ * layers / 10).distinct; s <- Vector(1f, 2f, 4f) yield
      val n = few.map { (name, i) =>
        val model = load(Vector(ResidualWrite(l, compiled(name)(l), s)))
        training.count(f => answer(f, model, blankId) == i) }.sum
      println(f"  write after layer $l%2d strength $s: ${n}%2d of ${few.size * training.size} on the training sentences")
      (l, s, n)
  val (layer, strength, _) = grid.maxBy(_._3)
  val byWrite = right(n => (load(Vector(ResidualWrite(layer, compiled(n)(layer), strength))), blankId), test)
  println(f"by a write after layer $layer, x$strength     right $byWrite%3d of $total")
  // the same name written after every layer from that one on
  val through = right(n => (load((layer until layers - 1).map(l => ResidualWrite(l, compiled(n)(l), 1f)).toVector),
    blankId), test)
  println(f"by writes after every layer from $layer   right $through%3d of $total")
  // CAN ONE POSITION HOLD TWO? The sum of two names' vectors in the one blank, against the two names as tokens. Right:
  // both of them likelier after the sentence than any of the other names
  def both(f: Frame, model: Decoder, slot: Vector[Int], i: Int, j: Int): Boolean =
    val (before, after) = (ids(f.before), ids(f.after))
    def fed(m: Decoder, tokens: Vector[Int], st: plain.State) =
      for
        t <- Tensor.ids[Loading](Shape(1, tokens.length), tokens*)
        r <- m.step[Loading](t, st)
      yield r
    val all = on(
      for
        st0 <- plain.fresh[Loading](256)
        a <- fed(plain, before, st0)
        b <- fed(model, slot, a._2)
        c <- fed(plain, after, b._2)
        row <- Tensor.cast[Loading](c._1, DType.F32)
        out <- Tensor.read[Loading](row)
      yield out)
    nameIds.indices.sortBy(k => -all(nameIds(k))).take(2).toSet == Set(i, j)
  val random = scala.util.Random(3)
  val pairs = Vector.fill(24)(random.shuffle(names.indices.toVector).take(2))
  var asTokens, asSum = 0
  for Vector(i, j) <- pairs do
    val written = compiled(names(i))(layer).zip(compiled(names(j))(layer)).map(_ + _)
    val model = load(Vector(ResidualWrite(layer, written, strength)))
    val words = ids(s" ${names(i)} and ${names(j)}")
    asTokens += test.count(f => both(f, plain, words, i, j))
    asSum += test.count(f => both(f, model, Vector(blankId), i, j))
  println(f"two names: as tokens right $asTokens%3d, as one summed write right $asSum%3d of ${pairs.size * test.size}")
  backend.close()
