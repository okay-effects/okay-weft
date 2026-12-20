package weft.graph.loop

/** the closed-form classes against the answers of okay-orchestra's generators (the keys the s12 tasks carry) */
class ClosedFormsSuite extends munit.FunSuite:
  private def ask(w: String) = Ask(w, AskKind.Typed(Ty.Dec))
  private def v(p: Problem): Double = Solve(p).fold(e => fail(e), _.answer.toDouble.getOrElse(fail("not a number")))
  private def near(got: Double, want: Double, tol: Double = 0.001) =
    assert(Math.abs(got - want) <= tol * Math.abs(want), s"$got, wanted $want")

  test("npv: the s12 tasks"):
    near(v(Npv(1000, List(500, 700, 500), 0.10, ask("Net present value?"))), 408.715251690458)
    near(v(Npv(1000, List(400, 400, 300, 700, 700), 0.05, ask("Net present value?"))), 1127.275500777282)
  test("real value: purchasing power of today's money"):
    near(v(RealValue(5000, 0.09, 0.03, 3, ask("worth after 3 years in PURCHASING POWER of today's money"))), 5925.674939852314)
    near(v(RealValue(1000, 0.07, 0.02, 5, ask("worth in purchasing power"))), 1270.3343148752615)
  test("growth: rate in percent, the absolute increase, the years to double"):
    near(v(Growth(120, 168.31, 5, ask("What is the compound annual growth rate, in percent?"))), 7.000482185607293)
    near(v(Growth(800, 1216.7, 3, ask("What is the total absolute increase over the period?"))), 416.7)
    near(v(Growth(120, 140.38, 4, ask("how many years does it take to DOUBLE?"))), 17.675417232609423)
  test("a rate asked as a percent value is 0.07 for 7%, not 700% (cagr-L1-s12-1)"):
    val r = Solve(Growth(120, 168.31, 5, Ask("compound annual growth rate, in percent", AskKind.Typed(Ty.Pct))))
    near(r.fold(e => fail(e), _.answer.toDouble.get), 0.07000482185607293)
  test("eoq: the quantity and the minimum total cost"):
    near(v(Eoq(1200, 100, 1.5, ask("The economic order quantity (units)?"))), 400)
    near(v(Eoq(2400, 25, 2, ask("The minimum total yearly cost of ordering plus holding?"))), 489.8979485566356)
  test("breakeven: with and without a tax"):
    near(v(Breakeven(40, 16, 48000, 0, 0, ask("How many units must be sold?"))), 2000)
    near(v(Breakeven(25, 15, 48000, 10000, 0.20, ask("How many units to reach a profit AFTER TAX of 10000?"))), 6050)
  test("elasticity: the new quantity and the change of revenue"):
    near(v(Elasticity(-1.2, 50, 60, 200, ask("What is the new quantity demanded?"))), 152)
    near(v(Elasticity(-2, 20, 18, 200, ask("What is the percent change in revenue?"))), 8)
    near(v(Elasticity(-0.5, 10, 9, 200, ask("What is the percent change in revenue?"))), -5.5)
  test("stats: mean, median, sample standard deviation"):
    val xs = List(92.0, 10, 76, 49, 95, 36, 47, 76, 47)
    near(v(Stats(xs, ask("What is the mean?"))), 58.666666666666664)
    near(v(Stats(List(45.0, 29, 82, 28, 87, 72, 29, 16, 30, 42, 33), ask("What is the median?"))), 33)
    near(v(Stats(List(33.0, 13, 20, 79, 7, 73, 57, 12, 38, 89, 33, 75, 71, 88), ask("What is the sample standard deviation (n - 1)?"))), 30.030387540359445)
  test("equilibrium: price and quantity, with a tax on the buyers"):
    near(v(Equilibrium(136, 3, 24, 1, 0, ask("What is the equilibrium PRICE paid by buyers?"))), 28)
    near(v(Equilibrium(135, 1, 11, 2, 5, ask("What is the equilibrium QUANTITY?"))), 90.33333333333333)
  test("a question the class does not know is refused, not guessed"):
    assert(Solve(Npv(1000, List(500), 0.1, ask("What colour is it?"))).isLeft)
