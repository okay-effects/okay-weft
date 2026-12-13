package weft.graph

import okay.effects.json.Json

/** A MODEL ON A GATEWAY OF ITS OWN, forked on demand: the stable okay-mlx gateway starts a child on a free port for a
 * model (`POST /admin/spawn`), shares it between the roles that ask for the same one, and stops it when the last
 * user releases it — so a small controller/coder never makes the thinker's gateway swap models. A refusal (no room,
 * an older gateway without /admin/spawn) leaves the endpoint as it was: the roles then share the gateway as before.
 * On by default (`ORCH_SPAWN=0` off). */
object Fork:
  private val leased = java.util.concurrent.ConcurrentLinkedQueue[(String, Int)]()
  private val hook = new java.util.concurrent.atomic.AtomicBoolean(false)

  private val children = java.util.concurrent.ConcurrentLinkedQueue[String]()

  /** a child leaves after idle seconds without a request, and the thinker may think longer than that: a read of its models now and then is a request */
  private def keepAlive(): Unit =
    val t = Thread(() =>
      while true do
        try Thread.sleep(120000L) catch case _: InterruptedException => ()
        children.forEach(e => try Post.get(e + "/v1/models") catch case x: Exception =>
          // a run that waits on a child that is gone hangs without an error: say so, loudly, where the log is read
          System.err.println(s"[fork] WARNING: $e does not answer (${x.getMessage}): the run will hang on it; stop it and start again")))
    t.setDaemon(true); t.setName("fork-keepalive"); t.start()

  def enabled: Boolean = !sys.env.get("ORCH_SPAWN").contains("0")

  /** the endpoint to use for `model` asked of the gateway at `endpoint` */
  def lease(endpoint: String, model: String): String =
    if !enabled then endpoint
    else
      try
        val r = Json.fromText(Post.json(endpoint + "/admin/spawn", Json.obj("model" -> Json.str(model)).render, 600000L))
        val port = r("port").int
        val uri = java.net.URI.create(endpoint)
        leased.add((endpoint, port))
        val e = s"${uri.getScheme}://${uri.getHost}:$port"
        children.add(e)
        if hook.compareAndSet(false, true) then
          Runtime.getRuntime.addShutdownHook(Thread(() => releaseAll()))
          keepAlive()
        System.err.println(s"[fork] $model on $e")
        e
      catch case e: Exception =>
        System.err.println(s"[fork] $model stays on $endpoint (${e.getMessage})")
        endpoint

  def releaseAll(): Unit =
    var l = leased.poll()
    while l != null do
      try Post.json(l._1 + "/admin/spawn/release", Json.obj("port" -> Json.num(l._2)).render, 10000L)
      catch case _: Exception => ()
      l = leased.poll()
