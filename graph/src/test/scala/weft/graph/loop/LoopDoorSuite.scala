package weft.graph.loop

class LoopDoorSuite extends munit.FunSuite:
  private val prose = "A table has 7 slots. Insert keys 10, 17, 3 with h(k) = k mod 7 and linear probing step 1. " +
    "At which slot does the key 3 land?"
  private val model = Hashing(7, List(10, 17, 3), ProbeRule.Linear(1), 3, Ask("slot of 3", AskKind.Index(0)))

  test("loop_solve: the task's prose in, the answer, why and the trace out; state reads it back by id"):
    val dir = java.nio.file.Files.createTempDirectory("loopdoor")
    val host = new ChatHost((_, _, _) => (ModelJson.encode(model).render, 10))
    val r = LoopDoor.solve(prose, 10000, dir, host)
    assertEquals(r.field("state").map(_.string), Some("answered"), r.render)
    assert(r.field("answer").isDefined && r.field("trace").exists(_.string.startsWith(dir.toString)), r.render)
    val id = r.field("run").get.string
    assertEquals(LoopDoor.state(id, dir).field("answer"), r.field("answer"))
    assertEquals(LoopDoor.state("nothing", dir).field("state").map(_.string), Some("unknown"))

  test("loop_solve: a run longer than the wait is followed by id"):
    val dir = java.nio.file.Files.createTempDirectory("loopdoor")
    val gate = new java.util.concurrent.CountDownLatch(1)
    val host = new ChatHost((_, _, _) => { gate.await(); (ModelJson.encode(model).render, 10) })
    val r = LoopDoor.solve(prose, 200, dir, host)
    assertEquals(r.field("state").map(_.string), Some("running"), r.render)
    gate.countDown()
    val id = r.field("run").get.string
    val until = System.currentTimeMillis() + 10000
    while LoopDoor.state(id, dir).field("state").exists(_.string == "running") && System.currentTimeMillis() < until do
      Thread.sleep(50)
    assertEquals(LoopDoor.state(id, dir).field("state").map(_.string), Some("answered"))

  test("a refusal carries what to do with it: say it, do not guess"):
    val dir = java.nio.file.Files.createTempDirectory("loopdoor")
    java.nio.file.Files.createDirectories(dir.resolve("r1"))
    java.nio.file.Files.writeString(dir.resolve("r1/result.json"), """{"exit":"no hypothesis survived its checks"}""")
    val s = LoopDoor.state("r1", dir)
    assertEquals(s.field("state").map(_.string), Some("exited"))
    assertEquals(s.field("say").map(_.string), Some(LoopDoor.refusalSay))
    assert(LoopDoor.state("r1", dir).field("exit").isDefined)

  test("follow: one call waits for a running loop's end (not a poll a turn)"):
    val dir = java.nio.file.Files.createTempDirectory("loopdoor")
    val gate = new java.util.concurrent.CountDownLatch(1)
    val host = new ChatHost((_, _, _) => { gate.await(); (ModelJson.encode(model).render, 10) })
    val id = LoopDoor.solve(prose, 100, dir, host).field("run").get.string
    assertEquals(LoopDoor.follow(id, 200, dir).field("state").map(_.string), Some("running"), "gave up at its wait")
    new Thread(() => { Thread.sleep(300); gate.countDown() }).start()
    assertEquals(LoopDoor.follow(id, 10000, dir).field("state").map(_.string), Some("answered"))

  test("loops started at one instant: each runs and has its own answer"):
    val dir = java.nio.file.Files.createTempDirectory("loopdoor")
    val lost = java.util.concurrent.ConcurrentLinkedQueue[String]()
    for n <- 1 to 1500 do
      val start = new java.util.concurrent.CyclicBarrier(2)
      val pair = List(10 -> "3", 11 -> "4").map { (key, slot) =>
        val told = s"A table has 7 slots, h(k) = k mod 7, linear probing step 1. Insert key $key. Its slot?"
        val of = Hashing(7, List(key), ProbeRule.Linear(1), 7, Ask("its slot", AskKind.Index(0)))
        val t = new Thread(() => {
          start.await()
          val r = LoopDoor.solve(told, 10000, dir, new ChatHost((_, _, _) => (ModelJson.encode(of).render, 10)))
          if !r.field("answer").map(_.string).contains(slot) then lost.add(s"round $n: ${r.render.take(300)}")
        })
        t.start(); t }
      pair.foreach(_.join())
    assert(lost.isEmpty, s"${lost.size} lost, first: ${lost.peek}")
