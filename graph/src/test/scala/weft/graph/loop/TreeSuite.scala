package weft.graph.loop

import okay.calc.Rational
import Val.*

/** THE TREE'S LAWS, on random values of random types (seeded), and the edits on a model as a writer would write it */
class TreeSuite extends munit.FunSuite:
  private def q(s: String) = VQty(Q.parse(s).get)

  /** a circuit-like model: a record with a list of cases, an optional, a quantity of a fixed dimension */
  private val part = Ty.Variant("kind", List(
    "resistor" -> Ty.Record(List("name" -> Ty.Text, "value" -> Ty.Qty(Some(Q.parse("1 ohm").get.quantity.dim)))),
    "source" -> Ty.Record(List("name" -> Ty.Text, "volts" -> Ty.Qty(None)))))
  private val circuitTy = Ty.Record(List("parts" -> Ty.Many(part), "note" -> Ty.Optional(Ty.Text),
    "ask" -> Ty.Record(List("unit" -> Ty.Text))))
  private val circuit = VRec(List(
    "parts" -> VList(List(
      VCase("source", List("name" -> VText("V1"), "volts" -> q("12 V"))),
      VCase("resistor", List("name" -> VText("R1"), "value" -> q("100 ohm"))),
      VCase("resistor", List("name" -> VText("R2"), "value" -> q("220 ohm"))))),
    "note" -> VOpt(None),
    "ask" -> VRec(List("unit" -> VText("mA")))))
  private def p(s: String) = Path.parse(s).fold(e => fail(e), identity)

  test("a path is the text the validator writes for a mention, and back"):
    assertEquals(p("parts[1].value"), (Path.root / "parts")(1) / "value")
    assertEquals(p("parts[1].value").show, "parts[1].value")
    assertEquals(p(""), Path.root)
    assertEquals(p("[0].x").show, "[0].x")
    for bad <- List("a..b", ".a", "a[x]", "a[1", "a b") do assert(Path.parse(bad).isLeft, bad)

  test("get, put, insert and delete by path"):
    assertEquals(Tree.get(circuit, p("parts[2].value")), Right(q("220 ohm")))
    assert(Tree.get(circuit, p("parts[5]")).left.exists(_.contains("parts[5]")))
    val v = Tree.put(circuit, p("parts[2].value"), q("330 ohm")).toOption.get
    assertEquals(Tree.get(v, p("parts[2].value")), Right(q("330 ohm")))
    assertEquals(Tree.get(v, p("parts[1]")), Tree.get(circuit, p("parts[1]")))   // nothing else moved
    val r3 = VCase("resistor", List("name" -> VText("R3"), "value" -> q("1 kohm")))
    val w = Tree.insert(circuit, p("parts[3]"), r3).toOption.get
    assertEquals(Tree.get(w, p("parts[3].name")), Right(VText("R3")))
    val d = Tree.delete(w, p("parts[0]")).toOption.get
    assertEquals(Tree.get(d, p("parts")).map(Tree.children(_).size), Right(3))
    assert(Tree.insert(circuit, p("parts[9]"), r3).isLeft)

  test("the typed edits: a wrong value is refused with its place, a physical form is read by the type of its place"):
    assertEquals(Typing.check(circuitTy, circuit), Nil)
    val bad = Typing.edit(circuitTy, circuit, Edit.Put(p("parts[1].value"), q("3 m")))
    assert(bad.left.exists(_.contains("parts[1].value")), bad)
    val v = Typing.putText(circuitTy, circuit, p("parts[1].value"), "2.2 kohm").fold(e => fail(e), identity)
    assertEquals(Tree.get(v, p("parts[1].value")), Right(q("2.2 kohm")))
    assert(Typing.putText(circuitTy, circuit, p("parts[1].value"), "two").isLeft)
    // an optional's place: the value goes inside it, and a delete empties it
    val n = Typing.edit(circuitTy, circuit, Edit.Put(p("note"), VText("bridge"))).fold(e => fail(e), identity)
    assertEquals(Tree.get(n, p("note")), Right(VOpt(Some(VText("bridge")))))
    assertEquals(Typing.edit(circuitTy, n, Edit.Delete(p("note"))), Right(circuit))
    // a required field cannot go; an unknown field cannot come
    assert(Typing.edit(circuitTy, circuit, Edit.Delete(p("ask"))).left.exists(_.contains("ask: missing")))
    assert(Typing.edit(circuitTy, circuit, Edit.Insert(p("colour"), VText("red")))
      .left.exists(_.contains("no such field")))
    assertEquals(Typing.at(circuitTy, circuit, p("parts[0].volts")), Right(Ty.Qty(None)))
    assert(Typing.at(circuitTy, circuit, p("parts[0].value")).isLeft)        // a source has no value

  test("diff gives the smallest edits: one changed value deep in a model is one put"):
    val v = Tree.put(circuit, p("parts[2].value"), q("330 ohm")).toOption.get
    assertEquals(Patch.diff(circuit, v), List(Edit.Put(p("parts[2].value"), q("330 ohm"))))
    assertEquals(Patch.diff(circuit, circuit), Nil)

  test("rewriting: bottom-up, top-down, with paths, to a fixed point"):
    // every resistance in kohm doubled; the rest untouched
    val doubled = Tree.bottomUp(circuit) {
      case VQty(x) if x.text.endsWith("ohm") => q(s"${x.quantity.value * Rational(2)} ohm") }
    assertEquals(Tree.get(doubled, p("parts[1].value")).map(_.show), Right(q("200 ohm").show))
    assertEquals(Tree.get(doubled, p("parts[0].volts")), Right(q("12 V")))
    // names upper-cased only under parts
    val up = Tree.bottomUpAt(circuit)((at, x) => x match
      case VText(s) if at.startsWith(p("parts")) => VText(s.toLowerCase)
      case other => other)
    assertEquals(Tree.get(up, p("parts[0].name")), Right(VText("v1")))
    assertEquals(Tree.get(up, p("ask.unit")), Right(VText("mA")))
    // a list flattened by a rule to a fixed point
    val nested = VList(List(VList(List(Val.int(1), VList(List(Val.int(2))))), Val.int(3)))
    val flat = Tree.rewrite(nested) { case VList(xs) if xs.exists(_.isInstanceOf[VList]) =>
        Some(VList(xs.flatMap { case VList(ys) => ys; case y => List(y) }))
      case _ => None }
    assertEquals(flat, Right(VList(List(Val.int(1), Val.int(2), Val.int(3)))))
    assert(Tree.rewrite(Val.int(0), limit = 5) { case VInt(n) => Some(VInt(n + 1)); case _ => None }.isLeft)
    assertEquals(Tree.topDown(circuit)(PartialFunction.empty), circuit)
    assertEquals(Tree.find(circuit) { case VCase("resistor", _) => true; case _ => false }.map(_.show),
      List("parts[1]", "parts[2]"))

  // ---------- the laws, on random trees ----------

  private val rnd = scala.util.Random(20261218)
  private val atoms = List(Ty.Bool, Ty.Int, Ty.Frac, Ty.Pct, Ty.Dec, Ty.Text, Ty.Ip, Ty.Date, Ty.Qty(None),
    Ty.Enum(List("x", "y", "z")))
  private def genTy(depth: Int): Ty =
    if depth == 0 || rnd.nextInt(3) == 0 then atoms(rnd.nextInt(atoms.size))
    else rnd.nextInt(4) match
      case 0 => Ty.Many(genTy(depth - 1))
      case 1 => Ty.Optional(genTy(depth - 1))   // optionals of optionals too: they are joined (Typing.normal)
      case 2 => Ty.Record((0 until 1 + rnd.nextInt(3)).toList.map(i => s"f$i" -> genTy(depth - 1)))
      case _ => Ty.Variant("t", (0 until 1 + rnd.nextInt(3)).toList.map(i =>
        s"c$i" -> Ty.Record((0 until rnd.nextInt(3)).toList.map(j => s"g$j" -> genTy(depth - 1)))))
  private def gen(ty: Ty): Val = ty match
    case Ty.Bool => VBool(rnd.nextBoolean())
    case Ty.Int => Val.int(rnd.nextInt(20))
    case Ty.Frac => VFrac(Rational(rnd.nextInt(9), 1 + rnd.nextInt(9)))
    case Ty.Pct => VPct(Rational(rnd.nextInt(100), 100))
    case Ty.Dec => VDec(Rational(rnd.nextInt(1000), 100))
    case Ty.Text => VText(List("a", "b", "R1", "Ann")(rnd.nextInt(4)))
    case Ty.Ip => VIp(rnd.nextInt(1 << 30).toLong)
    case Ty.Date => VDate(java.time.LocalDate.of(2026, 1 + rnd.nextInt(12), 1 + rnd.nextInt(28)))
    case Ty.Qty(_) => q(s"${rnd.nextInt(50)} V")
    case Ty.Enum(os) => VEnum(os(rnd.nextInt(os.size)))
    case Ty.Many(i) => VList(List.fill(rnd.nextInt(4))(gen(i)))
    case Ty.Optional(i) => VOpt(if rnd.nextBoolean() then Some(gen(i)) else None)
    case Ty.Record(fs) => VRec(fs.map((k, t) => k -> gen(t)))
    case Ty.Variant(_, cs) => val (t, r) = cs(rnd.nextInt(cs.size)); VCase(t, r.fields.map((k, ft) => k -> gen(ft)))
    case other => fail(s"no generator for $other")
  /** the raw values (optionals of optionals among them) and their normal forms, on which paths are one place each */
  private val raw = List.fill(2000) { val t = genTy(4); (t, gen(t), gen(t)) }
  private val samples = raw.map((t, a, b) => (Typing.normal(t), Tree.normal(a), Tree.normal(b)))

  test("law: an optional of an optional is joined (the monad's join), in the type and in the value, once"):
    assertEquals(Typing.normal(Ty.Optional(Ty.Optional(Ty.Int))), Ty.Optional(Ty.Int))
    assertEquals(Tree.normal(VOpt(Some(VOpt(Some(Val.int(1)))))), VOpt(Some(Val.int(1))))
    assertEquals(Tree.normal(VOpt(Some(VOpt(None)))), VOpt(None))
    // a list of lists is not joined: rows are rows
    assertEquals(Typing.normal(Ty.Many(Ty.Many(Ty.Int))), Ty.Many(Ty.Many(Ty.Int)))
    for (t, a, _) <- raw do
      assertEquals(Typing.normal(Typing.normal(t)), Typing.normal(t))
      assertEquals(Tree.normal(Tree.normal(a)), Tree.normal(a))
      assertEquals(Typing.check(t, a), Nil, s"$t $a")                       // a raw value is checked by its normal form
      assertEquals(Typing.check(Typing.normal(t), Tree.normal(a)), Nil)

  test("law: a generated value is a value of its type"):
    for (t, a, _) <- samples do assertEquals(Typing.check(t, a), Nil, s"$t $a")

  test("law: every node is found again by its path, and its path text reads back to it"):
    for (_, a, _) <- samples; (at, n) <- Tree.nodes(a) do
      assertEquals(Tree.get(a, at), Right(n), s"$at in $a")
      assertEquals(Path.parse(at.show), Right(at))

  test("law: putting what is there changes nothing; get after put gives what was put"):
    for (_, a, b) <- samples; (at, _) <- Tree.nodes(a) do
      assertEquals(Tree.put(a, at, Tree.get(a, at).toOption.get), Right(a))
      assertEquals(Tree.put(a, at, Val.int(7)).flatMap(Tree.content(_, at)), Right(Val.int(7)))

  test("law: the diff of two values is a patch from one to the other, and a typed one"):
    for (t, a, b) <- samples do
      val d = Patch.diff(a, b)
      assertEquals(Patch(a, d), Right(b), s"$a -> $b by $d")
      assertEquals(Typing.patch(t, a, d), Right(b), s"typed: $a -> $b by $d")
      assertEquals(Patch.diff(a, a), Nil)

  test("law: rewriting by the identity is the identity; a rewrite sees every node once"):
    for (_, a, _) <- samples do
      assertEquals(Tree.bottomUp(a)(PartialFunction.empty), a)
      assertEquals(Tree.topDown(a)(PartialFunction.empty), a)
      var seen = 0
      Tree.bottomUpAt(a)((_, x) => { seen += 1; x })
      def count(x: Val): Int = 1 + Tree.children(x).map(count).sum
      assertEquals(seen, count(a))
      assert(Tree.nodes(a).size <= seen)

  test("a type is well formed, or says why not"):
    assertEquals(Typing.wellFormed(circuitTy), Nil)
    assertEquals(Typing.wellFormed(Ty.Optional(Ty.Optional(Ty.Int))), Nil)   // joined, not refused
    assertEquals(Typing.wellFormed(Ty.Record(List("a" -> Ty.Int, "a" -> Ty.Text))), List("the field 'a' twice"))
    for (t, _, _) <- samples do assertEquals(Typing.wellFormed(t), Nil, t.toString)

  // ---------- a real model, edited through its tree and solved again ----------

  private val prose = "A 5 V source drives a 100 ohm resistor. What current flows from the source, in mA?"
  private val model = ModelJson.decode(
    """{"class":"circuit","parts":[{"name":"V1","kind":"Source","value":"5 V","between":{"a":"top","b":"ground"}},""" +
    """{"name":"R1","kind":"Resistor","value":"100 ohm","between":{"a":"top","b":"ground"}}],"ground":"ground",""" +
    """"ask":{"what":"What current flows from the source, in mA?",""" +
    """"kind":{"t":"Quantity","unit":"mA","relTolerance":0.02}},"unused":[]}""")
    .fold(e => fail(e), identity)
  private def answer(m: Problem) = Solve(m).map(_.answer.toDouble.get).fold(e => fail(e), identity)

  test("a model is a tree: a resistor's value put in its physical form, the model solved again"):
    assertEquals(Typing.check(Problem.typed.ty, Problem.typed.toVal(model)), Nil)
    assertEqualsDouble(answer(model), 50.0, 1e-9)
    val m2 = Typing.putTextOf(model, p("parts[1].value"), "250 ohm").fold(e => fail(e), identity)
    assertEqualsDouble(answer(m2), 20.0, 1e-9)
    assertEquals(Typing.diffOf(model, m2).map(_.show), List("put parts[1].value = 250 ohm"))
    assertEquals(Typing.patchOf(model, Typing.diffOf(model, m2)), Right(m2))
    // a wrong edit is refused by the type of its place, with the place (any dimension is a Qty here: the validator
    // checks the dimension of a part, not its type)
    assert(Typing.putTextOf(model, p("parts[1].value"), "two hundred").left.exists(_.contains("parts[1].value")))
    assert(Typing.putTextOf(model, p("parts[1].kind"), "Capacitor").isLeft)
    // the whole model rewritten: every resistance doubled
    val m3 = Typing.rewriteOf(model) {
      case VQty(x) if x.text.endsWith("ohm") => q(s"${x.quantity.value * Rational(2)} ohm") }
      .fold(e => fail(e), identity)
    assertEqualsDouble(answer(m3), 25.0, 1e-9)
    assertEquals(Tree.find(Problem.typed.toVal(model)) { case VQty(_) => true; case _ => false }.map(_.show),
      List("parts[0].value", "parts[1].value"))
