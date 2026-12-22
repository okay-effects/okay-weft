package weft.graph.mcp

/** THE DOOR'S LIST: the loop's tools alone unless WEFT_DOOR_GRAPH=1, the loop first; its description says when */
class DoorSuite extends munit.FunSuite:
  test("the loop's tools are listed, the orchestrator's not by default"):
    assume(!Door.graphShown, "WEFT_DOOR_GRAPH=1 in this environment")
    assertEquals(Door.specs.map(_.name), List("loop_solve", "loop_status"))
    assert(Door.graphSpecs.map(_.name).contains("graph_solve"), "the orchestrator's tools still there to be shown")

  test("loop_solve's description tells an agent to call it first for a number or a choice"):
    val d = Door.loopSpecs.head.description
    assert(d.contains("CALL IT FIRST") && d.contains("number") && d.contains("choice"), d)
