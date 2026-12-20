package weft.app

import java.nio.file.Files

class SandboxSuite extends munit.FunSuite:
  test("a command that finishes is read: output and code") {
    val o = Sandbox.run(Seq("sh", "-c", "echo hello; echo oops 1>&2; exit 3"), 10000)
    assertEquals(o.ending, Sandbox.Ending.Exited(3))
    assert(o.output.contains("hello") && o.output.contains("oops"), o.output)
    assert(!o.ok)
  }
  test("a command that runs too long is killed with what it started, and says so") {
    val o = Sandbox.run(Seq("sh", "-c", "sleep 30 & echo started; sleep 30"), 700)
    assertEquals(o.ending, Sandbox.Ending.TimedOut)
    assert(o.output.contains("started"), o.output)
    assert(o.millis < 15000, o.millis.toString)
  }
  test("output is cut at the cap, a missing program is an ending, not an exception") {
    val o = Sandbox.run(Seq("sh", "-c", "yes | head -c 100000"), 10000, maxOutput = 1000)
    assertEquals(o.output.length, 1000)
    assert(o.cut)
    assert(Sandbox.run(Seq("/no/such/program"), 1000).ending.isInstanceOf[Sandbox.Ending.CouldNotStart])
  }

class DraftSuite extends munit.FunSuite:
  private val base = """{"model_type":"qwen3","hidden_size":8,"num_hidden_layers":4,"num_attention_heads":2,
    |"num_key_value_heads":1,"head_dim":4,"intermediate_size":16,"vocab_size":32,"eos_token_id":7,"rms_norm_eps":1e-6,
    |"rope_theta":1000000.0,"quantization":{"group_size":64,"bits":4}}""".stripMargin
  private lazy val source =
    val d = Files.createTempDirectory("draftsrc"); Files.writeString(d.resolve("config.json"), base); d.toString
  private def esc(s: String) = s.replace("\\", "\\\\")

  test("check: a good derive, patch and program draft pass") {
    assert(Draft.check(s"""{"kind":"derive","from":"${esc(source)}","layers":"pairs"}""").ok)
    assert(Draft.check(s"""{"kind":"patch","from":"${esc(source)}","patch":{"add_eos":[3]}}""").ok)
    assert(Draft.check(s"""{"kind":"program","from":"${esc(source)}","source":"class X(config: String) extends weft.models.LmFamily"}""").ok)
  }

  test("check: every fault is said in words, and nothing is made") {
    def errors(t: String) = Draft.check(t).errors.mkString
    assert(errors("{oops").startsWith("not JSON"))
    assert(errors("""{"kind":"derive"}""").nonEmpty)
    assert(errors(s"""{"kind":"derive","from":"${esc(source)}","layers":"0,9"}""").contains("layers"))
    assert(errors(s"""{"kind":"patch","from":"${esc(source)}","patch":{"logit_scale":0}}""").nonEmpty)
    assert(errors(s"""{"kind":"patch","from":"${esc(source)}","patch":{}}""").contains("a patch says something"))
    assert(errors(s"""{"kind":"program","from":"${esc(source)}","source":"class X(c: String) extends weft.models.LmFamily { ProcessBuilder }"}""")
      .contains("ProcessBuilder"))
    assert(errors(s"""{"kind":"magic","from":"${esc(source)}"}""").contains("unknown kind"))
  }

  test("run: a draft that does not check is not made, and nothing is launched") {
    var launched = false
    val r = Draft.run("""{"kind":"derive","from":"/no/such","layers":"pairs"}""", "0123456789abcdef", "hi",
      launch = (_, _) => { launched = true; Sandbox.Outcome(Sandbox.Ending.Exited(0), "", 0, false) })
    assert(r.isLeft)
    assert(!launched)
  }

  test("run: the draft's model exists for the run only, in its own name, and the command is budgeted") {
    val id = "feedfacefeedface"
    var seen = Seq.empty[String]
    var existedDuring = false
    val r = Draft.run(s"""{"kind":"patch","from":"${esc(source)}","patch":{"add_eos":[3]}}""", id, "hi", Draft.Budget(5, 512, 7),
      launch = (c, ms) =>
        seen = c; existedDuring = Files.exists(Create.target(Draft.modelName(id)).resolve("config.json"))
        assertEquals(ms, 5000L)
        Sandbox.Outcome(Sandbox.Ending.Exited(0), "ok", 1, false))
    assertEquals(r.map(_.output), Right("ok"))
    assert(existedDuring)
    assert(!Files.exists(Create.target(Draft.modelName(id)).getParent.getParent), "the draft's model is removed")
    assert(seen.contains("-Xmx512m") && seen.contains("local/draft-feedfacefeedface") && seen.contains("7"), seen.toString)
  }
