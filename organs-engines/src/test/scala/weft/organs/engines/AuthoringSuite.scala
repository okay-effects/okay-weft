package weft.organs.engines

import Authoring.*

class AuthoringSuite extends munit.FunSuite:
  private def relation(name: String) = relations.find(_.name == name).get

  test("every reference passes its own gate and is right") {
    for r <- relations do
      val rules = admit(r.reference.replaceAll("\n\\s+", "\n"), r.name).fold(e => fail(s"${r.name}: $e"), identity)
      assertEquals(gate(rules, r.name, examples(r, 4, 1)), Right(()), r.name)
      assert(right(rules, r, 100), r.name)
  }

  test("rules are taken out of an answer's prose") {
    val answer = "Sure:\n```\ncoparent(X, Y) :- parent(X, C),\n  parent(Y, C), X != Y.\n```\nThis works."
    assert(admit(extract(answer), "coparent").isRight)
  }

  test("a rule that forgets X != Y is refused with the case that shows it") {
    val rules = admit("coparent(X, Y) :- parent(X, C), parent(Y, C).", "coparent").toOption.get
    val why = gate(rules, "coparent", examples(relation("coparent"), 1, 1)).left.toOption.get
    assert(why.contains("must be"), why)
    assert(!right(rules, relation("coparent")))
  }

  test("what may not be written: facts, rules of parent, an unsafe rule, another predicate") {
    assert(admit("parent(X, Y) :- parent(Y, X).", "coparent").isLeft)
    assert(admit("", "coparent").isLeft)
    assert(admit("coparent(X, Y) :- parent(X, C).", "coparent").isLeft)
    assert(admit("other(X, Y) :- parent(X, Y).", "coparent").isLeft)
  }

  test("a learned relation joins the engine only through the gate, survives saving, and is answered by its rules") {
    val good = Grown.install("coparent", "coparent(X, Y) :- parent(X, C), parent(Y, C), X != Y.")
      .fold(e => fail(e), identity)
    assert(Grown.install("coparent", "coparent(X, Y) :- parent(X, C), parent(Y, C).").isLeft)
    val (back, refused) = Grown.load(Grown.save(Vector(good)) + "% relation: cousin\ncousin(X, Y) :- parent(X, Y).\n")
    assertEquals(back.map(_.intent), Vector("coparent"))
    assertEquals(refused.size, 1)
    assertEquals(Grown.answer(back)(Kin.family, Kin.Term("co-parents", "Anna")), Right(Vector("Ivan")))
    assertEquals(Grown.answer(back)(Kin.family, Kin.Term("siblings", "Anna")), Right(Vector("Boris")))
    val organ = Grown.organ(back)
    import okay.scala3.*
    val open = weft.organs.Installed.install(Grown.organ(back, open = true), Kin.cases(40, 1), Seq("en"))
      .fold(b => fail(b.mkString("; ")), identity)
    val says = weft.organs.Weigh.handler((_, _, hole) =>
      hole.options.map(o => if o == weft.organs.Read.other then 1.0 else 0.0))(
      weft.organs.Read[Kin.Family, Kin.Term, Vector[String], weft.organs.Weigh](open, Kin.family,
        "Where was Anna born?", weft.organs.Bar.none, "en"))
    okay.scala3.run(says) match
      case weft.organs.Reply.Unread(why, _) => assert(why.contains("none of the options"), why)
      case other => fail(other.toString)
    assert(weft.organs.Installed.install(organ, Grown.cases(back, 20, 1) ++ Kin.cases(40, 1), Seq("en")).isRight)
  }

  test("every word a reader may be offered has its line") {
    val words = Kin.relations ++ relations.map(_.words) :+ weft.organs.Read.other
    assertEquals(words.filterNot(Grown.lines.contains), Vector.empty[String])
  }

  test("a relation the author named itself is installed by the asker's examples and survives saving with them") {
    val oracle = examples(relation("half_sibling"), 4, 1)
    val rules = relation("half_sibling").reference.replace("half_sibling(", "rel(").replaceAll("\n\\s+", "\n")
    val grown = Grown.grow("step siblings", "half_sibling", "one parent in common", rules, oracle)
      .fold(e => fail(e), identity)
    assert(Grown.grow("siblings", "half_sibling", "x", rules, oracle).isLeft)
    assert(Grown.grow("new ones", "half_sibling", "x", "rel(X, Y) :- parent(X, Y).", oracle).isLeft)
    val (back, refused) = Grown.load(Grown.save(Vector(grown)))
    assertEquals(refused, Vector.empty[String])
    assertEquals(back.map(l => (l.word, l.line, l.intent)), Vector(("step siblings", "one parent in common", "half_sibling")))
    val f = oracle.head.family
    assertEquals(Grown.pairs(back)("step siblings", f), oracle.head.expected)
  }

  test("an author's predicate named after its relation is read as rel; an ambiguous program is left as written"):
    val mine = "cousins(X, Y) :- parent(G, A), parent(A, X), parent(G, B), parent(B, Y), A != B."
    assert(Grown.underRel(mine).startsWith("rel(X, Y) :- "))
    val helped = "two(X, Y) :- parent(X, Y).\nsteps(X, Y) :- parent(P, Y), not two(X, P)."
    assert(Grown.underRel(helped).contains("rel(X, Y) :- parent(P, Y), not two(X, P)."))
    val both = "a(X, Y) :- parent(X, Y).\nb(X, Y) :- parent(Y, X)."
    assertEquals(Grown.underRel(both), both)
