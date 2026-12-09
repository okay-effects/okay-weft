package weft.models

/** loading a model's own PROGRAM (a class in a jar named by config.json): on the JVM, by a class loader */
object Programs:
  def load(jar: java.nio.file.Path, cls: String, configText: String): LmFamily =
    val loader = java.net.URLClassLoader(Array(jar.toUri.toURL), getClass.getClassLoader)
    loader.loadClass(cls).getConstructor(classOf[String]).newInstance(configText).asInstanceOf[LmFamily]
