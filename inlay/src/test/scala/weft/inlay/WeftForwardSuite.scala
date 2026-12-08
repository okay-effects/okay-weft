package weft.inlay

import okay.inlay.*
import weft.mlx.MlxBackend

/** the law of okay-inlay (decoded weights = the interpreter), on Weft's backends */
class WeftForwardSuite extends munit.FunSuite:
  private val status = Cat("status", Vector("paid", "unpaid"))
  private val ask = Cat("ask", Vector("paid", "unpaid"))
  private val count = Cat("count", (0 to 64).map(_.toString).toVector)
  private val program = Program(Seq(status, ask),
    Seq(Layer(heads = Seq(Count(count, Seq(ask), Seq(status))))), maxLen = 64)
  private val statuses = Vector("paid", "unpaid", "unpaid", "paid", "unpaid", "unpaid", "unpaid")
  private val inputs = statuses.map(s => Map("status" -> Val.C(Some(s))): Interpret.Record) :+
    (Map("ask" -> Val.C(Some("unpaid"))): Interpret.Record)
  private val weights = Compile(program)

  test("the reference backend gives what the interpreter gives"):
    val got = WeftForward.records(program, weights, inputs, weft.ReferenceBackend())
    assertEquals(got.last("count"), Interpret.run(program, inputs).last("count"))
    assertEquals(got.last("count"), Val.C(Some("5")))

  test("MLX gives it too"):
    val got = WeftForward.records(program, weights, inputs, MlxBackend(Map.empty))
    assertEquals(got.last("count"), Val.C(Some("5")))

  test("a program with an MLP (a rule) agrees on both backends"):
    val x = Cat("x", Vector("a", "b"))
    val y = Cat("y", Vector("a", "b"))
    val p = Program(Seq(x), Seq(Layer(rules = Seq(Rule(Seq(Guard.Is(x, "a")), Seq(Write.To(y, "b")))))), maxLen = 4)
    val in = Vector(Map("x" -> Val.C(Some("a"))): Interpret.Record, Map("x" -> Val.C(Some("b"))): Interpret.Record)
    val w = Compile(p)
    val ref = Interpret.run(p, in).map(r => Map("y" -> r("y")))
    assertEquals(WeftForward.records(p, w, in, weft.ReferenceBackend()).map(r => Map("y" -> r("y"))), ref)
    assertEquals(WeftForward.records(p, w, in, MlxBackend(Map.empty)).map(r => Map("y" -> r("y"))), ref)
