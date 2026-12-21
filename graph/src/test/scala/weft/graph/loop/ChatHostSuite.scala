package weft.graph.loop

class ChatHostSuite extends munit.FunSuite:
  private val table = Table(List(Column("n", Ty.Int)), List(List(Val.int(1)), List(Val.int(2))), Ask("the weirdness", AskKind.Count))
  private val prose = "A table has a column n with rows 1 and 2. What is the sum?"
  /** a class with no solver whose hypotheses are free answers (a table's are queries) */
  private val other = Other(List(Fact("first", Some(Val.int(1)), "rows 1"), Fact("second", Some(Val.int(2)), "and 2")),
    Nil, Ask("sum", AskKind.Count))

  private def scripted(replies: List[String]) =
    val it = replies.iterator
    new ChatHost((_, _, _) => (it.next(), 10))

  test("no solver: the model proposes, a second ask verifies a claim against the slice, the answer is a proved hypothesis"):
    val host = scripted(List(
      ModelJson.encode(table).render,
      """{"answers":[{"reading":"guess","python":["answer = 4"],"again":["answer = 2 + 2"]},{"reading":"the sum","python":["answer = sum(r[0] for r in rows)"],"again":["answer = sum(r['n'] for r in records)"]}]}""",
      """{"because":"'the sum'","reading":2}""", """{"because":"the sum","reading":1}""",
      """{"holds":true,"because":"1+2=3"}"""))
    val r = Loop.run("c1", prose, host, Store.memory)
    r match
      case Result.Answered(v, because, 1) =>
        assertEquals(v.toString, "3"); assert(because.exists(_.startsWith("model-check")), because.toString)
      case o => fail(o.toString)
    assertEquals(host.tokens.get, 50)   // the model, the queries, the choice twice, the check

  test("all refuted: the analysis names a cause, the amended model starts a cycle that is answered"):
    val fixed = table.copy(ask = Ask("sum of n", AskKind.Count))
    val host = scripted(List(
      ModelJson.encode(table).render,
      """{"answers":[{"reading":"x","python":["answer = 9"],"again":["answer = 3 * 3"]}]}""",
      """{"holds":false,"witness":"no"}""", """{"answers":[{"reading":"x again","python":["answer = 9"],"again":["answer = 9"]}]}""",
      """{"summary":"the ask is vague","causes":["the ask does not say sum of n"]}""",
      ModelJson.encode(fixed).render,
      """{"answers":[{"reading":"the sum","python":["answer = sum(r['n'] for r in records)"],"again":["answer = sum(r[0] for r in rows)"]}]}""",
      """{"holds":true,"because":"1+2"}"""))
    val store = Store.memory
    val r = Loop.run("c2", prose, host, store)
    assert(r.isInstanceOf[Result.Answered] && r.asInstanceOf[Result.Answered].cycles == 2, r.toString)
    assert(store.files("r".replace("r", "c2") + "/cycle-2/model.json").contains("amends: c2/cycle-1/analysis.json#the ask does not say sum of n"))

  test("a cause the model finds not real gives no amendment, and the loop exits with the analysis"):
    val host = scripted(List(ModelJson.encode(table).render,
      """{"answers":[{"reading":"x","python":["answer = 9"],"again":["answer = 3 * 3"]}]}""",
      """{"holds":false,"witness":"no"}""",
      """{"answers":[{"reading":"x again","python":["answer = 9"],"again":["answer = 9"]}]}""",
      """{"summary":"nothing found","causes":["maybe the unit"]}""", """{"fault":false}"""))
    assertEquals(Loop.run("c3", prose, host, Store.memory), Result.Exited("nothing found (no cause confirmed)", 1))

  test("the amendment as a patch: one place changed, the rest of the model kept; the second cycle is answered"):
    val host = scripted(List(
      ModelJson.encode(table).render,
      """{"answers":[{"reading":"x","python":["answer = 9"],"again":["answer = 3 * 3"]}]}""",
      """{"holds":false,"witness":"no"}""", """{"answers":[{"reading":"x again","python":["answer = 9"],"again":["answer = 9"]}]}""",
      """{"summary":"the ask is vague","causes":["the ask does not say sum of n"]}""",
      """{"put":[{"at":"ask.what","value":"sum of n"}]}""",
      """{"answers":[{"reading":"the sum","python":["answer = sum(r['n'] for r in records)"],"again":["answer = sum(r[0] for r in rows)"]}]}""",
      """{"holds":true,"because":"1+2"}"""))
    val store = Store.memory
    Loop.run("c4", prose, host, store) match
      case Result.Answered(v, _, 2) => assertEquals(v.toString, "3")
      case o => fail(o.toString)
    assert(store.files("c4/cycle-2/model.json").contains("\"what\":\"sum of n\""))

  test("a hypothesis names the places it uses: its check sees those and the ask, not the whole model"):
    var checked = ""
    val replies = Iterator(
      ModelJson.encode(other).render,
      """{"answers":[{"value":3,"reason":"1+2","uses":["facts[0].value","nowhere[3]"]}]}""",
      """{"holds":true,"because":"1+2"}""")
    val host = new ChatHost((_, u, _) => { val r = replies.next(); if r.contains("holds") then checked = u; (r, 10) })
    Loop.run("c5", prose, host, Store.memory) match
      case Result.Answered(v, _, 1) => assertEquals(v.toString, "3")
      case o => fail(o.toString)
    assert(checked.contains("facts[0]") && checked.contains("ask") && !checked.contains("facts[1]"), checked)
    assert(!checked.contains("nowhere"), checked)                          // not a place of the model: left out

  test("an empty answer is no hypothesis"):
    val host = new ChatHost((_, _, _) => ("""{"answers":[{"reason":"?","value":"","uses":[]}]}""", 1))
    assertEquals(host.hypothesise(other), Nil)
    for v <- List("[]", "\" , \"") do
      val h = new ChatHost((_, _, _) => (s"""{"answers":[{"reason":"?","value":$v,"uses":[]}]}""", 1))
      assertEquals(h.hypothesise(other), Nil, v)

  test("a quantity asked is answered as a number in the unit asked"):
    val other = ModelJson.decode("""{"class":"other","facts":[],"links":[],""" +
      """"ask":{"what":"how far, in m","kind":{"t":"Quantity","unit":"m","relTolerance":0.01}},"unused":[]}""")
      .fold(e => fail(e), identity)
    assertEquals(ChatHost.valueTy(other), Ty.Dec)
    val host = new ChatHost((_, _, _) => ("""{"answers":[{"reason":"15 m/s for 2.5 s","value":37.5,"uses":[]}]}""", 1))
    assertEquals(host.hypothesise(other).flatMap(_.expects).map(_.show), List("37.5"))
