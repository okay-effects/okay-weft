package weft.llm

import okay.effects.json.Json
import okay.llm.{Ask, Sampling}
import weft.app.Main

/** okay-llm's backend contract, over a real model on MLX */
class WeftBackendSuite extends munit.FunSuite:
  private lazy val backend = WeftBackend.open("Qwen3-0.6B-4bit", Main.resolve("Qwen3-0.6B-4bit"))
  override def afterAll(): Unit = backend.shutdown()

  private def ask(question: String, max: Int = 40) = Ask(Vector(Json.obj("role" -> Json.str("user"),
    "content" -> Json.str(question))), maxTokens = max, sampling = Sampling(temperature = Some(0.0)))

  test("the pieces make the text; the count is the prompt's; timing is filled"):
    val a = ask("Say hello in one short sentence.")
    val gen = backend.start(a)
    val pieces = Iterator.continually(gen.next()).takeWhile(_.isDefined).flatten.toVector
    gen.close()
    assert(pieces.nonEmpty)
    assertEquals(pieces.mkString, gen.text)
    assertEquals(gen.timing.promptTokens, backend.count(a))
    assert(gen.timing.tokens > 0)

  test("greedy answers equal the engine's own"):
    val a = ask("What is 2 + 2? Answer with the number only.", 20)
    val gen = backend.start(a)
    while gen.next().isDefined do ()
    gen.close()
    val engine = backend.engine.asInstanceOf[weft.app.Engine]
    val direct = engine.chat.tokenizer.decode(engine.generate(
      engine.chat.prompt(Ask.systemFirst(a.messages), a.tools,
        Map[String, Any]("enable_thinking" -> false, "preserve_thinking" -> true)).toVector, 20, _ => (), reuse = false))
    assertEquals(gen.text, direct)
