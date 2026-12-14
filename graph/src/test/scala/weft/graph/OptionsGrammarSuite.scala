package weft.graph

class OptionsGrammarSuite extends munit.FunSuite:
  private val options = Vector("yes", "no", "yes-no")

  private def walk(text: String, opts: Vector[String] = options): Option[OptionsGrammar.Mode] =
    text.foldLeft(Option(OptionsGrammar.start(opts)))((m, c) => m.flatMap(_.next(c)))

  test("only the options' characters, and the text may end only at a whole option") {
    assert(walk("yes").exists(_.done))
    assert(walk("ye").exists(m => !m.done))
    assert(walk("yes-n").exists(m => !m.done))   // one option begins another
    assert(walk("yes-no").exists(_.done))
    assert(walk("yes-no!").isEmpty)
    assert(walk("maybe").isEmpty)
    assert(walk("YES").isEmpty)                  // the symbol, as the schema writes it
  }

  test("every prefix the grammar keeps can still be finished") {
    val prefixes = options.flatMap(o => (1 to o.length).map(o.take)).distinct
    for p <- prefixes do
      val m = walk(p).getOrElse(fail(s"refused `$p`"))
      val canFinish = options.exists { o =>
        o.startsWith(p) && o.drop(p.length).foldLeft(Option(m))((s, c) => s.flatMap(_.next(c))).exists(_.done)
      }
      assert(canFinish || m.done, s"`$p` cannot be finished")
  }

  test("the constraint allows an option's tokens, and a stop only at an option's end") {
    val vocab = options.mkString.distinct.sorted.toVector
    val stop = vocab.size + 5
    val text: Int => String = i => if i < vocab.size then vocab(i).toString else "<stop>"
    def id(c: Char): Int = vocab.indexOf(c)
    val c = new OptionsConstraint(text, Set(stop), options)
    assert(!c.allows(stop))
    for ch <- "yes" do { assert(c.allows(id(ch)), s"refused `$ch`"); c.commit(id(ch)) }
    assert(c.complete)
    assert(c.allows(stop))
    assert(c.allows(id('-')))
    c.commit(id('-'))
    assert(!c.allows(stop), "in the middle of yes-no")
    assert(!c.allows(id('o')), "yeso is no option")
  }
