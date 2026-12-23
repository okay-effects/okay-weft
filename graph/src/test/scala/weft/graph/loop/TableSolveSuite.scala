package weft.graph.loop

class TableSolveSuite extends munit.FunSuite:
  private val cols = List(Column("region", Ty.Text), Column("product", Ty.Text), Column("amount", Ty.Int))
  private def row(r: String, p: String, a: Int) = List(Val.VText(r), Val.VText(p), Val.int(a))
  private val rows = List(row("South", "B", 83), row("East", "C", 118), row("South", "A", 50), row("South", "B", 180), row("South", "A", 21),
    row("North", "A", 117), row("East", "B", 32), row("North", "B", 166), row("North", "C", 82), row("West", "B", 107), row("South", "B", 85),
    row("North", "C", 32), row("West", "B", 133), row("South", "B", 169), row("West", "C", 198), row("South", "C", 149), row("East", "A", 157),
    row("East", "C", 45), row("East", "C", 91), row("West", "B", 102), row("South", "C", 105), row("South", "C", 39), row("East", "B", 56),
    row("North", "C", 107), row("West", "C", 185), row("East", "A", 159))
  private def ask(w: String, ty: Ty = Ty.Text) = Ask(w, AskKind.Typed(ty))
  private def run(w: String, ty: Ty = Ty.Text) = Solve(Table(cols, rows, ask(w, ty))).map(_.answer.show)

  test("the group with the largest total (groupby-L1/L2)"):
    assertEquals(run("Which region has the largest total amount?"), Right("South"))
  test("the total of a slice inside the group with the largest total (groupby-L3-s12-1: 293)"):
    assertEquals(run("What is the total amount of product C in the region with the largest total?", Ty.Int), Right("293"))
  test("plain aggregates and a slice"):
    assertEquals(run("What is the total amount of product C?", Ty.Int), Right("1151"))
    assertEquals(run("How many records are there?", Ty.Int), Right("26"))
    assertEquals(run("What is the largest amount?", Ty.Int), Right("198"))
  test("the one column of names is the group, whatever the table calls it"):
    val t = Table(List(Column("Город", Ty.Text), Column("amount", Ty.Int)), List(List(Val.VText("Львов"), Val.int(5)),
      List(Val.VText("Киев"), Val.int(9)), List(Val.VText("Львов"), Val.int(6))),
      ask("Which city has the largest total amount?"))
    assertEquals(Solve(t).map(_.answer.show), Right("Львов"))
  test("a tie for the largest is refused, not guessed"):
    val t = Table(cols, List(row("A", "x", 1), row("B", "x", 1)), ask("Which region has the largest total amount?"))
    assert(Solve(t).left.exists(_.contains("tie")))
