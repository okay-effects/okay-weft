package weft.graph.loop

import okay.effects.json.Json
import Val.*

/** THE EDITS A MODEL WRITES: its grammar admits a patch of THIS value only; a patch is read, made and checked; the
 * patch from one value to another, written in the language, is admitted by its grammar and makes the other value */
class PatchLangSuite extends munit.FunSuite:
  private def accepts(g: G, text: String): Boolean =
    val end = text.foldLeft(g)((h, c) => if h == G.Fail then G.Fail else h.d(c))
    end != G.Fail && end.nullable

  private val model = ModelJson.decode(
    """{"class":"circuit","parts":[{"name":"V1","kind":"Source","value":"5 V","between":{"a":"top","b":"ground"}},""" +
    """{"name":"R1","kind":"Resistor","value":"100 ohm","between":{"a":"top","b":"ground"}}],"ground":"ground",""" +
    """"ask":{"what":"What current flows from the source, in mA?",""" +
    """"kind":{"t":"Quantity","unit":"mA","relTolerance":0.02}},"unused":[]}""").fold(e => fail(e), identity)
  private val ty = Problem.typed.ty
  private val v = Problem.typed.toVal(model)
  private def answer(m: Problem) = Solve(m).map(_.answer.toDouble.get).fold(e => fail(e), identity)
  private def applied(patch: String) = PatchLang.applyTo(model, Json.fromText(patch))

  test("the grammar of a patch admits the places of this model and the values of their types, nothing else"):
    val g = PatchLang.grammar(ty, v)
    assert(accepts(g, """{"put":[{"at":"parts[1].value","value":"250 ohm"}],"append":[],"remove":[]}"""))
    assert(accepts(g, """{"put":[],"append":[],"remove":["parts[1]"]}"""))
    assert(!accepts(g, """{"put":[{"at":"parts[7].value","value":"250 ohm"}],"append":[],"remove":[]}"""))  // no place
    assert(!accepts(g, """{"put":[{"at":"parts[1].value","value":250}],"append":[],"remove":[]}"""))  // a Qty is text
    assert(!accepts(g, """{"put":[{"at":"parts[1].kind","value":"Capacitor"}],"append":[],"remove":[]}"""))  // no kind
    assert(accepts(g, """{"put":[],"append":[],"remove":["parts[1]","parts[0]"]}"""))
    assert(!accepts(g, """{"put":[],"append":[],"remove":["parts[1]","parts[1]"]}"""))    // a set of places
    assert(!accepts(g, """{"put":[],"append":[],"remove":["ground"]}"""))                  // not an item of a list
    assert(PatchLang.puts(ty, v).map(_._1).contains("ask.kind.unit"))

  test("a patch to a model: a resistor changed, one added in parallel, one removed; the model solved again"):
    assertEqualsDouble(answer(model), 50.0, 1e-9)
    val m2 = applied("""{"put":[{"at":"parts[1].value","value":"250 ohm"}],"append":[],"remove":[]}""")
    assertEqualsDouble(answer(m2.fold(e => fail(e), identity)), 20.0, 1e-9)
    val r2 = """{"name":"R2","kind":"Resistor","value":"100 ohm","between":{"a":"top","b":"ground"}}"""
    val m3 = applied(s"""{"put":[],"append":[{"to":"parts","value":$r2}],"remove":[]}""").fold(e => fail(e), identity)
    assertEqualsDouble(answer(m3), 100.0, 1e-9)                                    // two 100 ohm in parallel
    val m4 = PatchLang.applyTo(m3, Json.fromText("""{"put":[],"append":[],"remove":["parts[1]"]}"""))
    assertEqualsDouble(answer(m4.fold(e => fail(e), identity)), 50.0, 1e-9)
    // the edits a patch is: in the order made
    assertEquals(PatchLang.edits(ty, v, Json.fromText(
      """{"put":[{"at":"parts[1].value","value":"250 ohm"}],"append":[],"remove":["parts[0]"]}""")).map(_.map(_.show)),
      Right(List("put parts[1].value = 250 ohm", "delete parts[0]")))
    // a value not of its place's type is refused with its place
    assert(applied("""{"put":[{"at":"parts[1].value","value":"two"}],"append":[],"remove":[]}""")
      .left.exists(_.contains("parts[1].value")))

  test("the patch between two models, written in the language, is admitted by the grammar and makes the second"):
    val m2 = Typing.putTextOf(model, Path.parse("parts[1].value").toOption.get, "250 ohm").fold(e => fail(e), identity)
    val j = PatchLang.write(ty, v, Problem.typed.toVal(m2))
    assertEquals(j.render, """{"put":[{"at":"parts[1].value","value":"250 ohm"}],"append":[],"remove":[]}""")
    assert(accepts(PatchLang.grammar(ty, v), j.render))
    assertEquals(PatchLang.applyTo(model, j), Right(m2))

  // ---------- the law, on random values ----------

  private val rnd = scala.util.Random(181226)
  private val atoms = List(Ty.Bool, Ty.Int, Ty.Frac, Ty.Pct, Ty.Dec, Ty.Text, Ty.Ip, Ty.Date, Ty.Qty(None),
    Ty.Enum(List("x", "y", "z")))
  private def genTy(depth: Int): Ty =
    if depth == 0 || rnd.nextInt(3) == 0 then atoms(rnd.nextInt(atoms.size))
    else rnd.nextInt(4) match
      case 0 => Ty.Many(genTy(depth - 1))
      case 1 => Ty.Optional(genTy(depth - 1))
      case 2 => Ty.Record((0 until 1 + rnd.nextInt(3)).toList.map(i => s"f$i" -> genTy(depth - 1)))
      case _ => Ty.Variant("t", (0 until 1 + rnd.nextInt(3)).toList.map(i =>
        s"c$i" -> Ty.Record((0 until rnd.nextInt(3)).toList.map(j => s"g$j" -> genTy(depth - 1)))))
  private def gen(ty: Ty): Val = ty match
    case Ty.Bool => VBool(rnd.nextBoolean())
    case Ty.Int => Val.int(rnd.nextInt(20))
    case Ty.Frac => VFrac(okay.calc.Rational(rnd.nextInt(9), 1 + rnd.nextInt(9)))
    case Ty.Pct => VPct(okay.calc.Rational(rnd.nextInt(100), 100))
    case Ty.Dec => VDec(okay.calc.Rational(rnd.nextInt(1000), 100))
    case Ty.Text => VText(List("a", "b", "R1", "Ann")(rnd.nextInt(4)))
    case Ty.Ip => VIp(rnd.nextInt(1 << 30).toLong)
    case Ty.Date => VDate(java.time.LocalDate.of(2026, 1 + rnd.nextInt(12), 1 + rnd.nextInt(28)))
    case Ty.Qty(_) => VQty(Q.parse(s"${rnd.nextInt(50)} V").get)
    case Ty.Enum(os) => VEnum(os(rnd.nextInt(os.size)))
    case Ty.Many(i) => VList(List.fill(rnd.nextInt(4))(gen(i)))
    case Ty.Optional(i) => VOpt(if rnd.nextBoolean() then Some(gen(i)) else None)
    case Ty.Record(fs) => VRec(fs.map((k, t) => k -> gen(t)))
    case Ty.Variant(_, cs) => val (t, r) = cs(rnd.nextInt(cs.size)); VCase(t, r.fields.map((k, ft) => k -> gen(ft)))
    case other => fail(s"no generator for $other")

  test("law: the patch from a to b, as a writer would write it, is admitted by the grammar of a and makes b"):
    for _ <- 1 to 1000 do
      val t = Ty.Record(List("m" -> genTy(4)))               // a model is a record: its root is never put whole
      val (a, b) = (Tree.normal(gen(t)), Tree.normal(gen(t)))
      val j = PatchLang.write(t, a, b)
      assert(accepts(PatchLang.grammar(t, a), j.render), s"${j.render}\nfor $a")
      assertEquals(PatchLang.apply(t, a, j), Right(b), s"${j.render}\nfrom $a")
