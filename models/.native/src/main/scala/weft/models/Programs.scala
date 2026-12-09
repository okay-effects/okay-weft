package weft.models

/** a native binary holds no class loader: a model's own program (a jar) runs on the JVM build of Weft only */
object Programs:
  def load(jar: java.nio.file.Path, cls: String, configText: String): LmFamily =
    throw UnsupportedOperationException(
      s"the model's program $cls ($jar) is a JVM class: run this model with the JVM build of Weft (bin/weft)")
