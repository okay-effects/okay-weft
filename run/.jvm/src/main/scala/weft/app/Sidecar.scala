package weft.app

/** the JVM build runs a model's own program (a jar) itself: nothing to hand over */
object Sidecar:
  def delegate(args: Array[String]): Option[Int] = None
