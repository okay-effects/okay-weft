// okay-weft: a language for running language models; effects and handlers on okay-scala (see SPEC.md)
ThisBuild / scalaVersion := "3.3.8"
ThisBuild / organization := "io.github.okay-effects"
ThisBuild / version := "0.1.0-SNAPSHOT"
ThisBuild / scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-Wunused:imports,privates,locals",
  "-language:implicitConversions")
ThisBuild / resolvers += "okay-scala" at "https://okay-effects.github.io/okay-scala/maven"
ThisBuild / licenses := List("Apache-2.0" -> url("https://www.apache.org/licenses/LICENSE-2.0.txt"))

/** THE CORE: shapes, the graph, the Tensor effect, the reference handler (no native code) */
lazy val core = project.in(file("core"))
  .settings(name := "okay-weft",
    libraryDependencies ++= Seq(
      "io.github.okay-effects" %% "okay-scala" % "0.1.1",
      "org.scalameta" %% "munit" % "1.2.3" % Test))

lazy val root = project.in(file(".")).aggregate(core, mlxBackend, models, app, inlay, llmBridge, graph, graphMcp).settings(publish / skip := true)

/** THE MLX BACKEND: the Tensor effect on Apple's MLX through mlx-scala (JVM, FFM). A separate module: the core does
 * not depend on it, and it does not depend on okay-mlx */
val nativeLib = sys.env.get("MLX_SCALA_LIB").map(file).getOrElse(file("../mlx-scala/native-lib/out/lib")).getAbsoluteFile
lazy val mlxBackend = project.in(file("mlx")).dependsOn(core)
  .settings(name := "okay-weft-mlx",
    resolvers += "mlx-scala" at "https://sergey-scherbina.github.io/mlx-scala/maven",
    resolvers += "okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
    libraryDependencies ++= Seq("io.github.sergey-scherbina" %% "mlx-scala" % "0.1.0",
      "io.github.sergey-scherbina" %% "mlx-scala-llm" % "0.1.0",
      "org.scalameta" %% "munit" % "1.2.3" % Test),
    Test / fork := true,
    run / fork := true,
    javaOptions ++= Seq("--enable-native-access=ALL-UNNAMED", s"-Dokm.lib=$nativeLib/libokm.dylib", "-Xss16m"),
    Test / parallelExecution := false)

/** THE MODELS: architectures as programs over the Tensor effect (Qwen3 first). Backend-free: a program runs on any
 * handler of the effect. Reads a model's config.json and safetensors headers (JSON: okay-simple's value module) */
lazy val models = project.in(file("models")).dependsOn(core)
  .settings(name := "okay-weft-models",
    resolvers += "okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
    libraryDependencies ++= Seq("io.github.okay-effects" %% "okay-effects-json-value" % "0.1.1",
      "org.scalameta" %% "munit" % "1.2.3" % Test))

/** THE APP: `weft run` — a model directory, a prompt, tokens on the GPU. Tokenizer and chat template are mlx-scala's
 * (backend-independent code); the model itself is the Weft program of `models` on the MLX backend */
lazy val app = project.in(file("run")).dependsOn(models, mlxBackend, graphMcp)
  .settings(name := "okay-weft-run",
    resolvers += "mlx-scala" at "https://sergey-scherbina.github.io/mlx-scala/maven",
    libraryDependencies ++= Seq("io.github.sergey-scherbina" %% "mlx-scala-llm" % "0.1.0",
      "org.scalameta" %% "munit" % "1.2.3" % Test),
    Test / fork := true,
    run / fork := true,
    javaOptions ++= Seq("--enable-native-access=ALL-UNNAMED", s"-Dokm.lib=$nativeLib/libokm.dylib", "-Xss16m"),
    run / connectInput := true,
    Test / parallelExecution := false)

/** OKAY-INLAY ON WEFT (SPEC §14): a compiled okay-inlay program's weights run as a Weft program, on any backend.
 * The only module that knows both; neither okay-inlay nor Weft's core knows the other */
lazy val inlay = project.in(file("inlay")).dependsOn(core, mlxBackend % "test->compile")
  .settings(name := "okay-weft-inlay",
    resolvers += "okay-frames" at "https://okay-effects.github.io/okay-frames/maven",
    libraryDependencies ++= Seq("io.github.okay-effects" %% "okay-inlay" % "0.1.0",
      "org.scalameta" %% "munit" % "1.2.3" % Test),
    Test / fork := true,
    javaOptions ++= Seq("--enable-native-access=ALL-UNNAMED", s"-Dokm.lib=$nativeLib/libokm.dylib", "-Xss16m"),
    Test / parallelExecution := false)

/** WEFT AS OKAY-LLM'S BACKEND (SPEC §14): a model run by Weft answers okay-llm's `Llm` effect (okay-mlx's gateway and
 * agents use it as they use any backend). The only module that knows both; okay-llm does not know Weft */
lazy val llmBridge = project.in(file("llm")).dependsOn(app)
  .settings(name := "okay-weft-llm",
    resolvers += "okay-llm" at "https://okay-effects.github.io/okay-llm/maven",
    libraryDependencies ++= Seq("io.github.okay-effects" %% "okay-llm" % "0.1.0",
      "org.scalameta" %% "munit" % "1.2.3" % Test),
    Test / fork := true,
    javaOptions ++= Seq("--enable-native-access=ALL-UNNAMED", s"-Dokm.lib=$nativeLib/libokm.dylib", "-Xss16m"),
    Test / parallelExecution := false)

/** THE INFERENCE GRAPH (SPEC §17): a model plans and extends a graph of small model calls, an engine runs it level by
 * level. Backend-free: what does the work is a handler of the Exec effect */
lazy val graph = project.in(file("graph")).dependsOn(core)
  .settings(name := "okay-weft-graph",
    resolvers += "okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
    libraryDependencies ++= Seq("io.github.okay-effects" %% "okay-effects-json-value" % "0.1.1",
      "org.scalameta" %% "munit" % "1.2.3" % Test))

/** THE AGENT'S DOOR to the graph: MCP tools over stdio (`weft graph mcp`), on okay-mcp */
lazy val graphMcp = project.in(file("graph-mcp")).dependsOn(graph)
  .settings(name := "okay-weft-graph-mcp",
    resolvers ++= Seq("okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
      "okay-mcp" at "https://okay-effects.github.io/okay-mcp/maven"),
    libraryDependencies += "io.github.okay-effects" %% "okay-mcp" % "0.1.0")
