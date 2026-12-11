package weft.graph

import okay.effects.json.Json

/** A MODEL ON A GATEWAY OF ITS OWN, forked on demand: the stable okay-mlx gateway starts a child on a free port for a
 * model (`POST /admin/spawn`), shares it between the roles that ask for the same one, and stops it when the last
 * user releases it — so a small controller/coder never makes the thinker's gateway swap models. A refusal (no room,
 * an older gateway without /admin/spawn) leaves the endpoint as it was: the roles then share the gateway as before.
 * Used when `ORCH_SPAWN=1`. */
object Fork:
  private val leased = java.util.concurrent.ConcurrentLinkedQueue[(String, Int)]()
  private val hook = new java.util.concurrent.atomic.AtomicBoolean(false)

  def enabled: Boolean = sys.env.get("ORCH_SPAWN").contains("1")

  /** the endpoint to use for `model` asked of the gateway at `endpoint` */
  def lease(endpoint: String, model: String): String =
    if !enabled then endpoint
    else
      try
        val r = Json.fromText(Post.json(endpoint + "/admin/spawn", Json.obj("model" -> Json.str(model)).render, 600000L))
        val port = r("port").int
        val uri = java.net.URI.create(endpoint)
        leased.add((endpoint, port))
        if hook.compareAndSet(false, true) then Runtime.getRuntime.addShutdownHook(Thread(() => releaseAll()))
        val e = s"${uri.getScheme}://${uri.getHost}:$port"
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
