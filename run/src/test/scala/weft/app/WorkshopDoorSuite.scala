package weft.app

import okay.effects.json.Json
import okay.mcp.ToolCall

import java.nio.file.Files

class WorkshopDoorSuite extends munit.FunSuite:
  private val base = """{"model_type":"qwen3","hidden_size":8,"num_hidden_layers":4,"num_attention_heads":2,
    |"num_key_value_heads":1,"head_dim":4,"intermediate_size":16,"vocab_size":32,"eos_token_id":7,"rms_norm_eps":1e-6,
    |"rope_theta":1000000.0,"quantization":{"group_size":64,"bits":4}}""".stripMargin
  private lazy val source =
    val d = Files.createTempDirectory("doorsrc"); Files.writeString(d.resolve("config.json"), base); d.toString.replace("\\", "\\\\")

  private val shop = new Workshop(Files.createTempDirectory("doorshop"), new Workshop.Standard(Set("owner")))
  private val say: (Seq[String], Long) => Sandbox.Outcome = (c, _) =>
    Sandbox.Outcome(Sandbox.Ending.Exited(0), if c.contains("local/ref") then "no" else "4", 3, false)
  private def call(name: String, args: (String, String)*) =
    WorkshopDoor.answer(shop, ToolCall(name, Json.obj(args.map((k, v) => k -> Json.str(v))*)), say)
  private def text(r: okay.mcp.ToolResult): Json = Json.fromText(r.content.collect { case t: okay.mcp.Content.Text => t.text }.mkString)

  test("an agent forks, breaks a draft on purpose, and the live alias is unchanged; a passing draft is promoted and rolled back") {
    val good = s"""{"kind":"patch","from":"$source","patch":{"add_eos":[3]}}"""
    val a = text(call("workshop_commit", "draft" -> good))("version").string
    // the first version goes live only through the gate: no compare, no live
    assert(call("workshop_promote", "version" -> a, "alias" -> "live").isError)
    assertEquals(shop.alias("live"), None)
    val suite = """{"cases":[{"prompt":"2+2?","expect":"4"}]}"""
    // the reference answers "no": the draft is better, noWorse
    assertEquals(text(call("workshop_compare", "version" -> a, "reference" -> "local/ref", "suite" -> suite))("noWorse"), Json.bool(true))
    assert(!call("workshop_promote", "version" -> a, "alias" -> "live", "why" -> "passes").isError)
    assertEquals(shop.alias("live"), Some(a))
    // a broken draft is refused at commit; nothing moves
    val broken = s"""{"kind":"patch","from":"$source","patch":{"logit_scale":0}}"""
    assert(call("workshop_commit", "draft" -> broken).isError)
    assertEquals(shop.alias("live"), Some(a))
    // a draft kept under a free alias does not touch live
    val b = text(call("workshop_commit", "draft" -> s"""{"kind":"patch","from":"$source","patch":{"add_eos":[4]}}""", "parent" -> a))("version").string
    assert(!call("workshop_promote", "version" -> b, "alias" -> "try-1").isError)
    assertEquals(shop.alias("live"), Some(a))
    // a program needs the owner: the agent has no tool for approving
    assert(!WorkshopDoor.specs.exists(_.name.contains("approve")))
    val code = text(call("workshop_commit", "draft" -> s"""{"kind":"program","from":"$source","source":"class X(config: String) extends weft.models.LmFamily"}"""))("version").string
    shop.report(code, "agent", true, "compare of a program compiles it with scala-cli: the report is written directly here")
    assert(call("workshop_promote", "version" -> code, "alias" -> "live").isError)
    shop.approve(code, "owner", "read the source")
    assert(!call("workshop_promote", "version" -> code, "alias" -> "live").isError)
    assert(!call("workshop_rollback", "alias" -> "live", "why" -> "slow").isError)
    assertEquals(shop.alias("live"), Some(a))
    val kinds = shop.log.map(_("kind").string).toList
    assert(kinds.containsSlice(List("approve", "alias", "rollback")), kinds.toString)
  }

  test("run asks the version in the sandbox and says how it ended") {
    val v = text(call("workshop_commit", "draft" -> s"""{"kind":"patch","from":"$source","patch":{"add_eos":[5]}}"""))("version").string
    val r = text(call("workshop_run", "version" -> v, "prompt" -> "2+2?"))
    assertEquals(r("output").string, "4")
    assert(call("workshop_run", "version" -> "0000000000000000", "prompt" -> "x").isError)
  }
