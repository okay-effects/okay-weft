package weft.graph.loop

import okay.effects.json.Json
import Val.*

/** DEPENDENT TYPES: a table's rows typed by its columns — read, checked, written under a grammar, edited and patched by
 * the type each column names; a dependency is data, resolved against the value */
class DependentSuite extends munit.FunSuite:
  private def accepts(g: G, text: String): Boolean =
    val end = text.foldLeft(g)((h, c) => if h == G.Fail then G.Fail else h.d(c))
    end != G.Fail && end.nullable

  private val ask = """"ask":{"what":"the sum of n","kind":{"t":"Count"}},"unused":[]"""
  private def table(rows: String, cols: String = """[{"name":"n","ty":"Int"},{"name":"day","ty":"Date"}]""") =
    s"""{"class":"table","columns":$cols,"rows":$rows,$ask}"""
  private val good = table("""[[1,"2026-01-02"],[2,"2026-02-03"]]""")
  private val ty = Problem.typed.ty
  private def p(s: String) = Path.parse(s).toOption.get

  test("the cells of a table are read by the types their columns name"):
    val t = ModelJson.decode(good).fold(e => fail(e), identity)
    t match
      case Table(_, rows, _, _) =>
        assertEquals(rows.head, List(Val.int(1), VDate(java.time.LocalDate.of(2026, 1, 2))))
      case o => fail(o.toString)
    // a cell written as text is read by its column's type too
    assert(ModelJson.decode(table("""[["1","2026-01-02"]]""")).isRight)
    assert(ModelJson.decode(table("""[["x","2026-01-02"]]""")).left.exists(_.contains("rows[0][0]")))
    assert(ModelJson.decode(table("""[[1,"2026-01-02",3]]""")).left.exists(_.contains("rows[0]")))  // a cell too many

  test("the grammar binds the rows to the columns written before them: a cell not of its column cannot be written"):
    val g = G.of(ty)
    assert(accepts(g, good), good)
    assert(!accepts(g, table("""[["one","2026-01-02"]]""")))                  // an Int column
    assert(!accepts(g, table("""[[1,"Jan 2"]]""")))                           // a Date column
    assert(!accepts(g, table("""[[1]]""")))                                   // a cell too few
    assert(accepts(g, table("""[["a",true]]""", """[{"name":"who","ty":"Text"},{"name":"ok","ty":"Bool"}]""")))
    assert(accepts(g, table("""[]""")))

  test("a table is a value of its type; the type of a cell is its column's; edits and patches go by it"):
    val v = Problem.typed.toVal(ModelJson.decode(good).toOption.get)
    assertEquals(Typing.check(ty, v), Nil)
    assertEquals(Typing.at(ty, v, p("rows[1][1]")), Right(Ty.Date))
    assertEquals(Typing.at(ty, v, p("rows[0]")), Right(Ty.Tuple(List(Ty.Int, Ty.Date))))
    assert(Typing.putText(ty, v, p("rows[0][0]"), "five").isLeft)
    assert(Typing.putText(ty, v, p("rows[0][0]"), "5").isRight)
    // a column's type changed alone leaves its cells of the old type: refused; with its cells, a good patch
    val col = Edit.Put(p("columns[0].ty"), VEnum("Text"))
    assert(Typing.edit(ty, v, col).left.exists(_.contains("rows[0][0]")))
    val cells = List(Edit.Put(p("rows[0][0]"), VText("one")), Edit.Put(p("rows[1][0]"), VText("two")))
    assert(Typing.patch(ty, v, col :: cells).isRight)
    // the patch language: a cell's value is written by its column's type
    val g = PatchLang.grammar(ty, v)
    assert(accepts(g, """{"put":[{"at":"rows[0][0]","value":7}],"append":[],"remove":[]}"""))
    assert(!accepts(g, """{"put":[{"at":"rows[0][0]","value":"seven"}],"append":[],"remove":[]}"""))
    assert(accepts(g, """{"put":[],"append":[{"to":"rows","value":[3,"2026-03-04"]}],"remove":[]}"""))
    assert(PatchLang.shown(ty, v).contains("rows[0][0] = 1 (Int)"), PatchLang.shown(ty, v))

  test("a dependency is on fields before it; the family is data, resolved against the value"):
    val rows = Ty.Dep(Family.ManyOf(Family.Each(Path.root / "columns", Family.Named(Path.root / "ty"))))
    val cols = Ty.Many(Ty.Record(List("ty" -> Ty.Enum(Ty.named.keys.toList))))
    assertEquals(Typing.wellFormed(Ty.Record(List("columns" -> cols, "rows" -> rows))), Nil)
    assertEquals(Typing.wellFormed(Ty.Record(List("rows" -> rows, "columns" -> cols))),
      List("rows: depends on 'columns', which does not come before it"))
    val v = VRec(List("columns" -> VList(List(VRec(List("ty" -> VEnum("Pct")))))))
    assertEquals(Dep.resolve(List("columns" -> cols, "rows" -> rows), v).map(_.last._2),
      Right(Ty.Many(Ty.Tuple(List(Ty.Pct)))))
    assert(Family.Named(Path.root / "ty").resolve(VRec(List("ty" -> VText("Money")))).isLeft)  // names no type

