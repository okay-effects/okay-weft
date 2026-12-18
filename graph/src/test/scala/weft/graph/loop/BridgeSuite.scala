package weft.graph.loop

import okay.effects.shape.{JsonSchema, Schema}
import okay.effects.json.Json

class BridgeSuite extends munit.FunSuite:
  test("the type of a model, as okay-simple's schema: JSON Schema of it, and its meta-schema round trip") {
    val s = Bridge.schema(ModelJson.schema)
    assert(Json.print(JsonSchema.node(s)).contains("\"oneOf\""))
    assertEquals(Schema.shape.decode(Schema.shape.encode(s)), Right(s))
  }
  test("what the loop writes, okay-simple's decoder reads: a model through the schema of its type") {
    val sub = Subnet(Addr(Ip4.parse("192.168.4.77").get), 22, Ask("broadcast", AskKind.Typed(Ty.Ip)))
    val t = Table(List(Column("n", Ty.Int), Column("ratio", Ty.Frac)), List(List(Val.int(1), Val.VFrac(okay.calc.Rational(1, 3)))),
      Ask("x", AskKind.Count))
    val s = okay.effects.shape.Schema.structural(Bridge.schema(ModelJson.schema))
    for p <- List[Problem](sub, t) do
      val j = ModelJson.encode(p)
      assert(s.decode(j).isRight, s"$j: ${s.decode(j)}")
  }
  test("a scalar's wrong text is refused by the decoder with the type's name") {
    val sub = Subnet(Addr(Ip4.parse("192.168.4.77").get), 22, Ask("broadcast", AskKind.Typed(Ty.Ip)))
    val j = ModelJson.encode(sub).render.replace("192.168.4.77", "192.168.4.x")
    val s = okay.effects.shape.Schema.structural(Bridge.schema(ModelJson.schema))
    assert(s.decode(Json.fromText(j)).isLeft)
  }
