package weft.graph

import okay.effects.json.Json

/** A MODEL ON A GATEWAY OF ITS OWN, forked on demand: the stable okay-mlx gateway starts a child on a free port for a
 * model (`POST /admin/spawn`), shares it between the roles that ask for the same one, and stops it when the last
 * user releases it — so a small controller/coder never makes the thinker's gateway swap models. A refusal (no room,
 * an older gateway without /admin/spawn) leaves the endpoint as it was: the roles then share the gateway as before.
 * On by default (`ORCH_SPAWN=0` off).
 *
 * A CHILD THAT IS GONE (a gateway restart, a crash, a stop by another client) is leased again: a role asks through
 * `guarded`, and when its child does not answer the model is spawned anew and the request goes to the new port. The role
 * keeps the endpoint it was given (the first port); `current` says where that is now. */
object Fork:
  /** a lease: the gateway that forked the child, the model, and the endpoint the child answers on now */
  private final class Lease(val gateway: String, val model: String, @volatile var current: String)

  private val leases = java.util.concurrent.ConcurrentHashMap[String, Lease]()
  private val leased = java.util.concurrent.ConcurrentLinkedQueue[(String, Int)]()
  private val hook = new java.util.concurrent.atomic.AtomicBoolean(false)

  def enabled: Boolean = !sys.env.get("ORCH_SPAWN").contains("0")

  private def answers(e: String): Boolean = try { Post.get(e + "/v1/models"); true } catch case _: Exception => false

  /** a child leaves after idle seconds without a request, and the thinker may think longer than that: a read of its models
   * now and then is a request; a child that does not answer is leased again at once, not when a role next needs it */
  private def keepAlive(): Unit =
    val t = Thread(() =>
      while true do
        try Thread.sleep(120000L) catch case _: InterruptedException => ()
        leases.values.forEach(l => if !answers(l.current) then
          System.err.println(s"[fork] ${l.current} does not answer: leasing ${l.model} again")
          try reconnect(l, l.current) catch case x: Exception => System.err.println(s"[fork] WARNING: ${x.getMessage}")))
    t.setDaemon(true); t.setName("fork-keepalive"); t.start()

  private def spawn(gateway: String, model: String): String =
    val r = Json.fromText(Post.json(gateway + "/admin/spawn", Json.obj("model" -> Json.str(model)).render, 600000L))
    val port = r("port").int
    val uri = java.net.URI.create(gateway)
    leased.add((gateway, port))
    s"${uri.getScheme}://${uri.getHost}:$port"

  /** the endpoint to use for `model` asked of the gateway at `endpoint` */
  def lease(endpoint: String, model: String): String =
    if !enabled then endpoint
    else
      try
        val e = spawn(endpoint, model)
        leases.put(e, Lease(endpoint, model, e))
        if hook.compareAndSet(false, true) then
          Runtime.getRuntime.addShutdownHook(Thread(() => releaseAll()))
          keepAlive()
        System.err.println(s"[fork] $model on $e")
        e
      catch case e: Exception =>
        System.err.println(s"[fork] $model stays on $endpoint (${e.getMessage})")
        endpoint

  /** the child of `l` that did not answer at `seen` is spawned again (once, however many roles found it gone), the gateway
   * itself perhaps restarting: tried for a few minutes */
  private def reconnect(l: Lease, seen: String): Unit = l.synchronized {
    if l.current == seen && !answers(seen) then
      var pause = 1000L
      val deadline = System.currentTimeMillis() + 300000L
      var done = false
      while !done do
        try
          val e = spawn(l.gateway, l.model)
          System.err.println(s"[fork] ${l.model} again on $e (was $seen)")
          l.current = e; done = true
        catch case x: Exception =>
          if System.currentTimeMillis() + pause > deadline then throw RuntimeException(s"${l.model} could not be leased again: ${x.getMessage}")
          Thread.sleep(pause); pause = math.min(pause * 2, 15000L)
  }

  /** run `f(url, retry limit in ms)` against the endpoint a role was given: if that is a forked child it is the child's
   * present endpoint, and a child that does not answer is leased again and the request repeated there. Any other
   * endpoint is `f` as it always was (the long retry of `Post.json`) */
  def guarded[A](endpoint: String)(f: (String, Long) => A): A =
    val l = leases.get(endpoint)
    if l == null then f(endpoint, Post.defaultLimit)
    else
      var tries = 0
      var out: Option[A] = None
      while out.isEmpty do
        val at = l.current
        try out = Some(f(at, 20000L))
        catch case x: Exception =>
          tries += 1
          if tries > 20 || answers(at) then throw x   // the child is up: the error is the request's own
          reconnect(l, at)
      out.get

  def releaseAll(): Unit =
    var l = leased.poll()
    while l != null do
      try Post.json(l._1 + "/admin/spawn/release", Json.obj("port" -> Json.num(l._2)).render, 10000L)
      catch case _: Exception => ()
      l = leased.poll()
