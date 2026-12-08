package weft.app

import _root_.mlx.llm.Models

class ShellSuite extends munit.FunSuite:
  override def munitIgnore: Boolean = Models.snapshot("mlx-community/Qwen3-0.6B-4bit").isEmpty

  test("a scripted session: commands, a question, a follow-up that needs the conversation"):
    val lines = scala.collection.mutable.Queue(
      "/models", "/think off", "/use Qwen3-0.6B-4bit", "My name is Zorblax. Remember it.",
      "What is my name? Answer with the name only.", "/clear", "/nonsense")
    val out = new StringBuilder
    Shell(None, () => if lines.isEmpty then null else lines.dequeue(), s => out.append(s)).run()
    val text = out.toString
    println(text)
    assert(text.contains("Qwen3-0.6B-4bit"), "the models are listed")
    assert(text.contains("using Qwen3-0.6B-4bit"))
    assert(text.contains("Zorblax"), "the second answer uses the conversation")
    assert(text.contains("no command /nonsense"))

  test("the next turn of a conversation takes its prefix from the cache and answers as if it had computed it"):
    val name = "Qwen3-0.6B-4bit"
    val a = Engine(name, Main.resolve(name))
    val b = Engine(name, Main.resolve(name))
    import okay.effects.json.Json
    def msg(r: String, c: String) = Json.obj("role" -> Json.str(r), "content" -> Json.str(c))
    val extra = Map[String, Any]("enable_thinking" -> false)
    val m1 = Vector(msg("user", "Name three fruits."))
    val p1 = a.chat.prompt(m1, Nil, extra).toVector
    val t1 = a.generate(p1, 40, _ => ())
    val m2 = m1 :+ msg("assistant", a.chat.tokenizer.decode(t1)) :+ msg("user", "Which one is yellow?")
    val p2 = a.chat.prompt(m2, Nil, extra).toVector
    val warm = a.generate(p2, 30, _ => ())
    val reusedByA = a.reused
    val cold = b.generate(p2, 30, _ => ())            // a fresh engine: nothing in its cache
    println(s"turn 2: ${p2.length} prompt tokens, $reusedByA taken from the cache; same answer as cold: ${warm == cold}")
    assert(reusedByA > p1.length / 2, s"only $reusedByA tokens reused")
    assertEquals(b.reused, 0)
    assertEquals(warm, cold)
    a.close(); b.close()
