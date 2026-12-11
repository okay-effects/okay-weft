package weft.graph

import okay.effects.json.Json

class JournalSuite extends munit.FunSuite:
  test("a run's first line is a header (models, parameters); a task's answer has an id") {
    val line = Json.fromText(Run.header("Qwen4", "Qwen3.5-4B", 39).render)
    assert(Run.isHeader(line))
    assertEquals(line("run").string, "orchestrator")
    assertEquals(line("planner").string, "Qwen4")
    assertEquals(line("executor").string, "Qwen3.5-4B")
    assertEquals(line("limit").int, 39)
    assertEquals(line("version").int, 1)
    assert(!Run.isHeader(Json.fromText("""{"id":"t1","answer":"2","tokens":5}""")))
  }

  test("a resumed run skips the header: the ids of an answers file are its tasks") {
    val f = java.nio.file.Files.createTempFile("answers", ".jsonl")
    try
      java.nio.file.Files.writeString(f, Run.header("p", "x", 1).render + "\n" +
        """{"id":"t1","answer":"2","tokens":5}""" + "\n")
      assertEquals(Run.done(f), Set("t1"))
    finally java.nio.file.Files.delete(f)
  }
