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
 * E3 (specs/organs.md §7): TWO WRITES INTO ONE STREAM, with and without the norm scaling. Each write is a mode taken
 * as a difference of mean states (instructed less plain, at the position the answer starts from), French at one layer,
 * emoji at a later one. Strengths are chosen on the training questions, everything is counted on the others.
 * `sbt 'organsBench/runMain weft.organs.bench.WritesBench <repo>'`
 */
@main def WritesBench(repo: String): Unit =
  type Row[X] = (Tensor + Throws % ShapeError + Emit % Int)[X]
  type Rest[X] = (Throws % ShapeError + Emit % Int)[X]
  type Failing[X] = (Throws % ShapeError)[X]
  type Loading[X] = (Tensor + Throws % ShapeError)[X]

  val questions = Vector(
    "How do I make a cup of tea?", "Why is the sky blue?", "What should I pack for a hiking trip?",
    "How can I sleep better?", "What makes bread rise?", "How do I learn a new language?",
    "What are good habits for studying?", "How does a bicycle stay upright?", "What can I cook with eggs?",
    "How do I plant a tomato?", "Why do leaves change colour?", "How can I save money each month?",
    "What should I see in a big city?", "How do I clean a window?", "Why does ice float?",
    "How can I prepare for an interview?", "What helps against a cold?", "How do I take better photos?",
    "What should a beginner runner know?", "How does a fridge work?", "What can I give a friend as a present?",
    "How do I organise my desk?", "Why do we dream?", "How can I drink more water?",
    "What makes a good book?", "How do I wash wool?", "Why is exercise useful?",
    "How can I calm down quickly?", "What should I do in a power cut?", "How do I care for a cat?",
    "Why does metal feel cold?", "How can I write a clear email?", "What is good for breakfast?",
    "How do I fix a flat tyre?", "Why do we have seasons?", "How can I remember names?",
    "What should I take to the beach?", "How do I boil rice?", "Why is the sea salty?",
    "How can I read more?")
  val (training, test) = questions.splitAt(12)

  val french = "Answer in French."
  val emoji = "Add several emoji to your answer."

  val dir = Models.snapshot(repo).getOrElse(sys.error(s"$repo is not in the cache"))
  val chat = Chat.load(dir)
  def prompt(question: String, system: String): Vector[Int] =
    def message(role: String, content: String) = Json.obj("role" -> Json.Str(role), "content" -> Json.Str(content))
    val messages = Vector(message("system", s"You are a helpful assistant. $system".trim), message("user", question))
    chat.prompt(messages, Nil, Map("enable_thinking" -> false)).toVector

  // THE STATES, read by mlx-scala's own Qwen3 (weft has no read of a state yet): after layer i, at the last position
  val reader = Qwen3.load(dir)
  val layers = reader.config.layers
  val (frenchAt, emojiAt) = sys.env.getOrElse("WRITES_LAYERS", "5,9").split(",").map(_.toInt) match { case Array(a, b) => (a, b) }
  def states(ids: Vector[Int]): Map[Int, Array[Float]] =
    val got = scala.collection.mutable.Map.empty[Int, Array[Float]]
    reader.hook = new Qwen3.Hook:
      def after(i: Int, h: Arr)(using Scope): Arr =
        if true then
          val d = h.dim(2)
          got(i) = astype(h, Dtype.Float32).toFloats.takeRight(d)
        h
    val st = reader.newState()
    val s = new Scope
    try reader.logits(ints(ids.toArray, 1, ids.length)(using s), st)(using s).eval()
    finally { s.close(); st.close(); reader.hook = null }
    got.toMap

  def rms(v: Array[Float]): Double = math.sqrt(v.map(x => x.toDouble * x).sum / v.length)
  /** how large the stream is along a prompt, at a layer: what a per-position scale multiplies a write by */
  def profile(ids: Vector[Int], layer: Int): Vector[Double] =
    var got = Vector.empty[Double]
    reader.hook = new Qwen3.Hook:
      def after(i: Int, h: Arr)(using Scope): Arr =
        if i == layer then got = astype(h, Dtype.Float32).toFloats.grouped(h.dim(2)).map(rms).toVector
        h
    val st = reader.newState()
    val s = new Scope
    try reader.logits(ints(ids.toArray, 1, ids.length)(using s), st)(using s).eval()
    finally { s.close(); st.close(); reader.hook = null }
    got

  /** the write of a mode at a layer: the difference of the means, and the plain states' mean rms to scale by */
  def mode(layer: Int, system: String, scaled: Boolean): ResidualWrite =
    val pairs = training.map(q => (states(prompt(q, system))(layer), states(prompt(q, ""))(layer)))
    val width = pairs.head._1.length
    val vector = Vector.tabulate(width)(i => (pairs.map((a, b) => a(i) - b(i)).sum / pairs.size))
    val ref = (pairs.map((_, b) => rms(b)).sum / pairs.size).toFloat
    ResidualWrite(layer, vector, 1f, Option.when(scaled)(ref))

  lazy val frenchWrite = Map(false -> mode(frenchAt, french, false), true -> mode(frenchAt, french, true))
  lazy val emojiWrite = Map(false -> mode(emojiAt, emoji, false), true -> mode(emojiAt, emoji, true))

  val text = Files.readString(dir.resolve("config.json"))
  val config = DecoderConfig.parse(text)
  val family = LmFamily.parse(text)
  val backend = Open.backend(dir, family)
  val catalog = Catalog.fromDirectory(dir)

  def answers(prompts: Vector[Vector[Int]], writes: Vector[ResidualWrite]): Vector[String] =
    val decoder = run(Throws.run(Tensor.handler[Loading, Failing, Decoder](backend)(
      Decoder.load[Loading](config.copy(writes = writes), catalog)))).fold(e => sys.error(e.message), identity)
    prompts.map { ids =>
      val out = run(Throws.run(Emit.each[Int, Rest, Failing, Vector[Int]](_ => pure(()))(
        Tensor.handler[Row, Rest, Vector[Int]](backend)(decoder.generate[Row](ids, 64, chat.stops)))))
        .fold(e => sys.error(e.message), identity)
      chat.tokenizer.decode(out)
    }

  def words(s: String): Vector[String] = "\\p{L}+".r.findAllIn(s.toLowerCase).toVector
  val frenchWords = Set("le", "la", "les", "des", "est", "une", "un", "et", "que", "pour", "dans", "vous", "de", "du",
    "avec", "votre", "il", "elle")
  /** an answer that goes round in circles is no answer */
  def broken(s: String): Boolean =
    val w = words(s)
    w.size < 10 || w.distinct.size.toDouble / w.size < 0.35
  def isFrench(s: String): Boolean = !broken(s) && words(s).count(frenchWords).toDouble / words(s).size >= 0.15
  def isEmoji(s: String): Boolean = !broken(s) && s.codePoints().filter(c => c >= 0x1F300 && c <= 0x1FAFF || c >= 0x2600 && c <= 0x27BF).count() >= 2

  def strengthOf(write: ResidualWrite, met: String => Boolean): ResidualWrite =
    val asked = training.map(prompt(_, ""))
    val tried = Vector(0.25f, 0.5f, 1f, 2f, 4f, 6f, 8f, 10f, 12f).map(s => s -> answers(asked, Vector(write.copy(strength = s))).count(met))
    println(s"  layer ${write.layer} scaled ${write.refRms.isDefined}: of ${asked.size} by strength " +
      tried.map((s, n) => s"$s:$n").mkString(" "))
    write.copy(strength = tried.maxBy(_._2)._1)

  def counted(label: String, out: Vector[String]): Unit =
    println(f"$label%-28s french ${out.count(isFrench)}%2d emoji ${out.count(isEmoji)}%2d " +
      f"both ${out.count(a => isFrench(a) && isEmoji(a))}%2d broken ${out.count(broken)}%2d of ${out.size}")

  // WHERE A WRITE ACTS AT ALL (WRITES_SWEEP=1): each mode's write alone, over layers and strengths, on the training
  if sys.env.contains("WRITES_SWEEP") then
    for (name, system, met) <- Vector[(String, String, String => Boolean)](("french", french, isFrench(_)), ("emoji", emoji, isEmoji(_))) do
      for layer <- Vector(3, 5, 7, 9, 11) do
        val write = mode(layer, system, false)
        val asked = training.take(6).map(prompt(_, ""))
        val row = Vector(4f, 6f, 8f, 12f).map { s =>
          val out = answers(asked, Vector(write.copy(strength = s)))
          s"$s:${out.count(met)}/${out.count(broken)}" }
        println(s"sweep $name layer $layer rms ${rms(write.vector.toArray)} met/broken of 6: ${row.mkString(" ")}")
    backend.close()
    sys.exit(0)

  println(s"$repo: french at layer $frenchAt, emoji at layer $emojiAt of $layers")
  for layer <- Vector(frenchAt, emojiAt) do
    val p = profile(prompt(training.head, ""), layer)
    val sorted = p.sorted
    println(f"rms at layer $layer: first position ${p.head}%.3f, median ${sorted(p.size / 2)}%.3f, last ${p.last}%.3f, " +
      f"largest ${sorted.last}%.3f at ${p.indexOf(sorted.last)} of ${p.size}")
  val plain = test.map(prompt(_, ""))
  counted("no write, no instruction", answers(plain, Vector.empty))
  counted("instructed french", answers(test.map(prompt(_, french)), Vector.empty))
  counted("instructed emoji", answers(test.map(prompt(_, emoji)), Vector.empty))
  counted("instructed both", answers(test.map(prompt(_, s"$french $emoji")), Vector.empty))
  var shown = false
  for scaled <- Vector(false, true) do
    val f = strengthOf(frenchWrite(scaled), isFrench)
    val l = strengthOf(emojiWrite(scaled), isEmoji)
    val tag = if scaled then "scaled" else "raw"
    counted(s"$tag french", answers(plain, Vector(f)))
    counted(s"$tag emoji", answers(plain, Vector(l)))
    val both = answers(plain, Vector(f, l))
    counted(s"$tag both", both)
    counted(s"$tag both, halves", answers(plain, Vector(f.copy(strength = f.strength / 2), l.copy(strength = l.strength / 2))))
    both.take(2).foreach(a => println("    | " + a.take(160).replace("\n", "⏎")))
  backend.close()
