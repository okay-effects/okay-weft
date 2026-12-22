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
