package weft.graph.loop

import okay.effects.json.Json

/** A TYPE AS JSON (specs/loop.md §3.6): read back to itself, its grammar built from the text at the other end, a list
 * of types any one of; and the loop's asks say the types their replies may be of */
class TyJsonSuite extends munit.FunSuite:
  private def accepts(g: G, text: String): Boolean =
    val end = text.foldLeft(g)((h, c) => if h == G.Fail then G.Fail else h.d(c))
    end != G.Fail && end.nullable

  private val rnd = scala.util.Random(20261218)
  private val atoms = List(Ty.Bool, Ty.Int, Ty.Frac, Ty.Pct, Ty.Dec, Ty.Text, Ty.Ip, Ty.Cidr, Ty.Date, Ty.Qty(None),
    Ty.Qty(Some(okay.calc.Dim.length)), Ty.Enum(List("x", "y")), Ty.Enum(Nil))
  private def genTy(depth: Int): Ty =
    if depth == 0 || rnd.nextInt(3) == 0 then atoms(rnd.nextInt(atoms.size))
    else rnd.nextInt(5) match
      case 0 => Ty.Many(genTy(depth - 1))
      case 1 => Ty.Optional(genTy(depth - 1))
      case 2 => Ty.Record((0 until rnd.nextInt(3)).toList.map(i => s"f$i" -> genTy(depth - 1)))
      case 3 => Ty.Tuple((0 until rnd.nextInt(3)).toList.map(_ => genTy(depth - 1)))
      case _ => Ty.Variant("t", (0 until 1 + rnd.nextInt(3)).toList.map(i =>
        s"c$i" -> Ty.Record((0 until rnd.nextInt(3)).toList.map(j => s"g$j" -> genTy(depth - 1)))))

  test("law: a type written as JSON reads back to itself (random types, the model's type, a dependent one)"):
    val tys = List.fill(1000)(genTy(4)) ++ List(Problem.typed.ty,
      Ty.Record(List("cols" -> Ty.Many(Ty.Record(List("ty" -> Ty.Enum(List("Int", "Date"))))),
        "rows" -> Ty.Dep(Family.ManyOf(Family.OptionalOf(Family.Each(Path.root / "cols",
          Family.Named(Path.root / "ty"))))), "fixed" -> Ty.Dep(Family.Fixed(Ty.Int)))))
    tys.foreach(t => assertEquals(TyJson.read(TyJson.write(t).render), Right(t)))

  test("what is no type is said in words"):
    assert(TyJson.read("\"Integer\"").left.exists(_.contains("'Integer' names no type")))
    assert(TyJson.read("""{"variant":"k","cases":[["a","Int"]]}""").left.exists(_.contains("not a record")))
    assert(TyJson.read("{").left.exists(_.startsWith("not JSON")))
    assert(TyJson.grammar("[]").isLeft)

  test("the grammar of the kind text is the type's; a list of types admits each"):
    val t = Problem.typed
    val table = """{"class":"table","columns":[{"name":"n","ty":"Int"}],"rows":[[1],[2]],""" +
      """"ask":{"what":"the sum of n","kind":{"t":"Count"}},"unused":[]}"""
    val p = ModelJson.decode(table).fold(e => fail(e), identity)
    val g = TyJson.grammar(TyJson.kind(List(t.ty))).fold(e => fail(e), identity)
    assert(accepts(g, ModelJson.encode(p).render))
    // the amendment: a patch to this model, or no fault
    val either = TyJson.grammar(TyJson.kind(List(PatchLang.ty(t.ty, t.toVal(p)), ChatHost.noFault)))
      .fold(e => fail(e), identity)
    assert(accepts(either, """{"fault":false}"""))
    assert(accepts(either, """{"put":[{"at":"rows[1][0]","value":3}],"append":[],"remove":[]}"""))
    assert(!accepts(either, """{"put":[{"at":"rows[1][0]","value":"x"}],"append":[],"remove":[]}"""))
    assert(!accepts(either, """{"put":[{"at":"rows[9][0]","value":3}],"append":[],"remove":[]}"""))

  test("a list may break the line before its first item, and then it has one"):
    val g = G.of(Ty.Record(List("xs" -> Ty.Many(Ty.Record(List("n" -> Ty.Int))), "ys" -> Ty.Many(Ty.Text))))
    for t <- List("""{"xs":[],"ys":[]}""", """{"xs":[{"n":1},{"n":2}],"ys":["a"]}""",
        "{\"xs\":[\n    {\"n\":1},{\"n\":2}],\"ys\":[ \"a\"]}") do
      assert(accepts(g, t), t)
      assert(scala.util.Try(Json.fromText(t)).isSuccess, t)
    for t <- List("{\"xs\":[\n],\"ys\":[]}", "{\"xs\":[ ],\"ys\":[]}", "{\"xs\":[\n\n{\"n\":1}],\"ys\":[]}",
        "{\"xs\":[\n" + " " * 17 + "{\"n\":1}],\"ys\":[]}", "{ \"xs\":[],\"ys\":[]}") do assert(!accepts(g, t), t)
    // a list whose items cannot be written stays the empty one, with nothing before its end
    val none = G.of(Ty.Many(Ty.Enum(Nil)))
    assert(accepts(none, "[]"))
    assertEquals(none.d('[').d('\n'), G.Fail)

  test("a mode constraint allows a token whose text walks the grammar on, and a stop only when it may end"):
    val vocab = Vector("{\"", "fault", "\":", "false", "true", "}", "x", "<stop>")
    val stop = vocab.size - 1
    val c = weft.graph.ModeConstraint(vocab, Set(stop), TyJson.mode(TyJson.kind(List(ChatHost.noFault))).toOption.get)
    def allowed = vocab.indices.filter(c.allows).map(vocab).toSet
    assertEquals(allowed, Set("{\""))
    List(0, 1, 2).foreach(c.commit)
    assertEquals(allowed, Set("false", "true"))
    c.commit(3); assertEquals(allowed, Set("}"))
    c.commit(5); assertEquals(allowed, Set("<stop>")); assert(c.complete)

  test("the loop's asks name the types of their replies; the writer's retry may be a patch or a model"):
    var seen = List.empty[List[Ty]]
    val good = """{"class":"table","columns":[{"name":"n","ty":"Int"}],"rows":[[17]],""" +
      """"ask":{"what":"the sum of n","kind":{"t":"Count"}},"unused":[]}"""
    // the model holds 17, the prose never states it: read and refuted: the retry may be a patch to it, or a model
    val host = new ChatHost((_, _, _, shape) => { seen = seen :+ shape; (good, 1) }, 1800)
    Modeller.buildTyped("a table", host.writeTyped)
    val p = ModelJson.decode(good).fold(e => fail(e), identity)
    val t = Problem.typed
    assertEquals(seen.head, List(t.ty))
    assertEquals(seen(1), List(PatchLang.ty(t.ty, t.toVal(p)), t.ty))
    // a hypothesis's `uses` are the model's places
    val g = G.of(ChatHost.answers(p))
    assert(accepts(g, """{"answers":[{"reason":"one row","value":17,"uses":["rows[0][0]"]}]}"""))
    assert(!accepts(g, """{"answers":[{"reason":"one row","value":1,"uses":["rows[5]"]}]}"""))

  test("a text may carry an escaped quote, so a reason can quote the task; a bare one ends it"):
    val g = G.of(ChatHost.verdict)
    assert(accepts(g, """{"because":"the task says \"twice\"\nso 4","holds":true,"witness":""}"""))
    assert(!accepts(g, """{"because":"a \q","holds":true,"witness":""}"""))

  test("a hypothesis's value is of the type asked: a decimal cannot be written as text"):
    val p = ModelJson.decode("""{"class":"other","facts":[],"links":[],""" +
      """"ask":{"what":"the mean","kind":{"t":"Typed","ty":"Dec"}},"unused":[]}""").fold(e => fail(e), identity)
    val g = G.of(ChatHost.answers(p))
    assert(accepts(g, """{"answers":[{"reason":"one row","value":0.0563,"uses":[]}]}"""))
    assert(!accepts(g, """{"answers":[{"reason":"one row","value":":dec 0.0563","uses":[]}]}"""))
    val host = new ChatHost((_, _, _) => ("""{"answers":[{"reason":"r","value":0.0563,"uses":[]}]}""", 1))
    assertEquals(host.hypothesise(p).flatMap(_.expects), List(Val.VDec(okay.calc.Rational.parse("0.0563").get)))
