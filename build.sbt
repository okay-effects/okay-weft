// okay-weft: a language for running language models; effects and handlers on okay-scala (see SPEC.md).
// Two platforms, one code: the JVM (FFM into the MLX library) and Scala Native (MLX called directly). A module is
// `<name>JVM` and `<name>Native`; the sources are shared, a platform's own sit in `.jvm/` and `.native/`.
import sbtcrossproject.CrossPlugin.autoImport.{crossProject, CrossType}
import scala.scalanative.build.*

ThisBuild / scalaVersion := "3.3.8"
ThisBuild / organization := "io.github.okay-effects"
ThisBuild / version := "0.1.0"
ThisBuild / scalacOptions ++= Seq("-Xmax-inlines:1024", "-deprecation", "-feature", "-unchecked", "-Wunused:imports,privates,locals",
  "-language:implicitConversions")
ThisBuild / resolvers += "okay-scala" at "https://okay-effects.github.io/okay-scala/maven"
ThisBuild / licenses := List("Apache-2.0" -> url("https://www.apache.org/licenses/LICENSE-2.0.txt"))
ThisBuild / homepage := Some(url("https://github.com/okay-effects/okay-weft"))
ThisBuild / developers := List(Developer("sergey-scherbina", "Sergiy Shcherbyna", "sergey.scherbina@gmail.com",
  url("https://github.com/sergey-scherbina")))
ThisBuild / scmInfo := Some(ScmInfo(url("https://github.com/okay-effects/okay-weft"),
  "scm:git@github.com:okay-effects/okay-weft.git"))
ThisBuild / versionScheme := Some("early-semver")
// `sbt --client` (code_check) leaves a server of 1 GB beside the model, for 7 days by default: here for 10 minutes
Global / serverIdleTimeout := Some(scala.concurrent.duration.DurationInt(10).minutes)

/** RELEASES, ON GITHUB PAGES: `sbt publish` writes the Maven repository into target/pages-maven, which goes to the
 * gh-pages branch under maven/ — https://okay-effects.github.io/okay-weft/maven */
val pagesRepository = settingKey[File]("the Maven repository a release is written to, for GitHub Pages")
ThisBuild / pagesRepository := (ThisBuild / baseDirectory).value / "target" / "pages-maven"
ThisBuild / publishTo := Some(MavenCache("pages", (ThisBuild / pagesRepository).value))
ThisBuild / Compile / packageDoc / publishArtifact := false

// the mlx-scala build used (MLX_SCALA_VERSION: a local dev version published with publishLocal; default the release)
val mlxScalaVersion = sys.env.getOrElse("MLX_SCALA_VERSION", "0.1.0")
val nativeLib = sys.env.get("MLX_SCALA_LIB").map(file).getOrElse(file("../mlx-scala/native-lib/out/lib")).getAbsoluteFile
val munit = Def.setting("org.scalameta" %%% "munit" % "1.2.3" % Test)

/** the JVM runs and tests in a forked process with native access to the MLX library */
val jvmNative = Seq(
  Test / fork := true,
  run / fork := true,
  javaOptions ++= Seq("--enable-native-access=ALL-UNNAMED", s"-Dokm.lib=$nativeLib/libokm.dylib", "-Xss16m"),
  Test / parallelExecution := false)
/** Scala Native links the MLX C library */
val nativeLinking = Seq(
  nativeConfig ~= (_.withMode(Mode.releaseFast).withLTO(LTO.none).withEmbedResources(true)
    .withLinkingOptions(Seq(s"-L$nativeLib", "-lmlxc", s"-Wl,-rpath,$nativeLib"))),
  Test / parallelExecution := false)

/** THE CORE: shapes, the graph, the Tensor effect, the reference handler (no native code) */
lazy val core = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("core"))
  .settings(name := "okay-weft",
    libraryDependencies ++= Seq("io.github.okay-effects" %%% "okay-scala" % "0.1.1", munit.value))

/** THE MLX BACKEND: the Tensor effect on Apple's MLX through mlx-scala. A separate module: the core does not depend
 * on it, and it does not depend on okay-mlx */
lazy val mlxBackend = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("mlx")).dependsOn(core)
  .settings(name := "okay-weft-mlx",
    resolvers += "mlx-scala" at "https://sergey-scherbina.github.io/mlx-scala/maven",
    resolvers += "okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
    libraryDependencies ++= Seq("io.github.sergey-scherbina" %%% "mlx-scala" % mlxScalaVersion,
      "io.github.sergey-scherbina" %%% "mlx-scala-llm" % mlxScalaVersion, munit.value))
  .jvmSettings(jvmNative)
  .nativeSettings(nativeLinking)

/** THE MODELS: architectures as programs over the Tensor effect. Backend-free: a program runs on any handler of the
 * effect. Reads a model's config.json and safetensors headers (JSON: okay-simple's value module) */
lazy val models = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("models")).dependsOn(core)
  .settings(name := "okay-weft-models",
    resolvers += "okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
    libraryDependencies ++= Seq("io.github.okay-effects" %%% "okay-effects-json-value" % "0.1.1", munit.value))

/** THE APP: `weft run` — a model directory, a prompt, tokens on the GPU. Tokenizer and chat template are mlx-scala's;
 * the model itself is the Weft program of `models` on the MLX backend. The HTTP server (`weft serve`) is the JVM's own */
lazy val app = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("run"))
  .dependsOn(models, mlxBackend, graphMcp)
  .settings(name := "okay-weft-run",
    resolvers += "mlx-scala" at "https://sergey-scherbina.github.io/mlx-scala/maven",
    libraryDependencies ++= Seq("io.github.sergey-scherbina" %%% "mlx-scala-llm" % mlxScalaVersion, munit.value))
  .jvmSettings(jvmNative)
  .jvmSettings(run / connectInput := true)
  .settings(Compile / mainClass := Some("weft.app.Main"))
  .nativeSettings(nativeLinking)

/** OKAY-INLAY ON WEFT (SPEC §14): a compiled okay-inlay program's weights run as a Weft program, on any backend.
 * The only module that knows both; neither okay-inlay nor Weft's core knows the other. JVM only for now */
lazy val inlay = project.in(file("inlay")).dependsOn(core.jvm, mlxBackend.jvm % "test->compile")
  .settings(name := "okay-weft-inlay",
    resolvers += "okay-frames" at "https://okay-effects.github.io/okay-frames/maven",
    libraryDependencies ++= Seq("io.github.okay-effects" %% "okay-inlay" % "0.1.0", "org.scalameta" %% "munit" % "1.2.3" % Test))
  .settings(jvmNative)


/** WEFT AS OKAY-LLM'S BACKEND (SPEC §14): a model run by Weft answers okay-llm's `Llm` effect (okay-mlx's gateway and
 * agents use it as they use any backend). The only module that knows both; okay-llm does not know Weft */
lazy val llmBridge = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("llm")).dependsOn(app)
  .settings(name := "okay-weft-llm",
    resolvers += "okay-llm" at "https://okay-effects.github.io/okay-llm/maven",
    libraryDependencies ++= Seq("io.github.okay-effects" %%% "okay-llm" % "0.1.0", munit.value))
  .jvmSettings(jvmNative)
  .nativeSettings(nativeLinking)

/** THE INFERENCE GRAPH (SPEC §17): a model plans and extends a graph of small model calls, an engine runs it level by
 * level. Backend-free: what does the work is a handler of the Exec effect */
lazy val graph = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("graph")).dependsOn(core)
  .settings(name := "okay-weft-graph",
    resolvers ++= Seq("okay-datalog" at "https://okay-effects.github.io/okay-datalog/maven",
      "okay-calc" at "https://okay-effects.github.io/okay-calc/maven"),
    resolvers += "okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
    libraryDependencies ++= Seq("io.github.okay-effects" %%% "okay-effects-json-value" % "0.1.1",
      // shapes: types as data (Form, Scalar, Schema), okay-simple 0.1.1 on Pages
      "io.github.okay-effects" %%% "okay-effects-shape" % "0.1.1",
      "io.github.okay-effects" %%% "okay-calc" % "0.1.0",
      "io.github.okay-effects" %%% "okay-datalog" % "0.1.0", munit.value))
  .jvmSettings(jvmNative)
  .nativeSettings(nativeLinking)
  // the loop's dates (Ty.Date) on Scala Native: java.time ported
  .nativeSettings(libraryDependencies += "io.github.cquiroz" %%% "scala-java-time" % "2.6.0")

/** THE AGENT'S DOOR to the graph: MCP tools over stdio (`weft graph mcp`), on okay-mcp */
lazy val graphMcp = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("graph-mcp"))
  .dependsOn(graph)
  .settings(name := "okay-weft-graph-mcp",
    resolvers ++= Seq("okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
      "okay-mcp" at "https://okay-effects.github.io/okay-mcp/maven"),
    libraryDependencies ++= Seq("io.github.okay-effects" %%% "okay-mcp" % "0.1.0", munit.value))
  .jvmSettings(jvmNative)
  .nativeSettings(nativeLinking)

/** ORGANS (specs/organs.md): a model extended by exact engines through one contract. The model's part is the `Weigh`
 * effect alone; no tensors here */
lazy val organs = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("organs")).dependsOn(core)
  .settings(name := "okay-weft-organs",
    resolvers += "okay-frames" at "https://okay-effects.github.io/okay-frames/maven",
    libraryDependencies ++= Seq("io.github.okay-effects" %%% "okay-frames" % "0.1.0", munit.value))
  .jvmSettings(jvmNative)
  .nativeSettings(nativeLinking)

/** REAL ENGINES AS ORGANS: exact arithmetic (okay-calc) and kinship over facts (okay-datalog), with their cases */
lazy val organsEngines = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("organs-engines"))
  .dependsOn(organs)
  .settings(name := "okay-weft-organs-engines",
    resolvers ++= Seq("okay-datalog" at "https://okay-effects.github.io/okay-datalog/maven",
      "okay-calc" at "https://okay-effects.github.io/okay-calc/maven",
      "okay-frames" at "https://okay-effects.github.io/okay-frames/maven"),
    libraryDependencies ++= Seq("io.github.okay-effects" %%% "okay-calc" % "0.1.0",
      "io.github.okay-effects" %%% "okay-datalog" % "0.1.0", munit.value))
  .jvmSettings(jvmNative)
  .nativeSettings(nativeLinking)

/** THE ORGANS AS TOOLS FOR AN AGENT: facts and a question in, an exact answer out; the models come as two
 * functions (the gateway that serves them gives them) */
lazy val organsDoor = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("organs-door"))
  .dependsOn(organsEngines)
  .settings(name := "okay-weft-organs-door",
    resolvers ++= Seq("okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
      "okay-datalog" at "https://okay-effects.github.io/okay-datalog/maven",
      "okay-calc" at "https://okay-effects.github.io/okay-calc/maven",
      "okay-frames" at "https://okay-effects.github.io/okay-frames/maven"),
    libraryDependencies ++= Seq("io.github.okay-effects" %%% "okay-effects-json-value" % "0.1.1", munit.value))
  .jvmSettings(jvmNative)
  .nativeSettings(nativeLinking)

/** ABILITIES (specs/abilities.md): what a local model can do exactly, as one thing — the organs and the loop behind one
 * `solve`, `teach` for what is missing. The gateway that serves it gives the model */
lazy val abilities = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("abilities"))
  .dependsOn(organsDoor, graph, steps)
  .settings(name := "okay-weft-abilities",
    resolvers ++= (organsDoor.jvm / resolvers).value ++ (steps.jvm / resolvers).value,
    libraryDependencies += munit.value)
  .jvmSettings(jvmNative)
  .nativeSettings(nativeLinking)

/** STEPS (specs/steps.md): a solver for tasks with no known answer — the model proposes a step, okay-proof's kernel
 * judges it. The program for the terminal and the bench are the JVM's own */
lazy val steps = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("steps")).dependsOn(graph)
  .settings(name := "okay-weft-steps",
    resolvers += "okay-proof" at "https://okay-effects.github.io/okay-proof/maven",
    resolvers ++= (graph.jvm / resolvers).value,
    libraryDependencies ++= Seq("io.github.okay-effects" %%% "okay-proof" % "0.1.0", munit.value))
  .nativeSettings(nativeLinking)

/** THE `Weigh` EFFECT ON A MODEL: an organ read by any `Lm` on any backend */
lazy val organsModel = crossProject(JVMPlatform, NativePlatform).crossType(CrossType.Pure).in(file("organs-model"))
  .dependsOn(organs, models)
  .settings(name := "okay-weft-organs-model",
    resolvers ++= Seq("okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
      "okay-frames" at "https://okay-effects.github.io/okay-frames/maven"),
    libraryDependencies += munit.value)
  .jvmSettings(jvmNative)
  .nativeSettings(nativeLinking)

/** the organs read by real models on the GPU, counted (a measure, not published) */
lazy val organsBench = project.in(file("organs-bench")).dependsOn(app.jvm, organsEngines.jvm, organsModel.jvm)
  .settings(name := "okay-weft-organs-bench", publish / skip := true,
    resolvers ++= Seq("mlx-scala" at "https://sergey-scherbina.github.io/mlx-scala/maven",
      "okay-simple" at "https://okay-effects.github.io/okay-simple/maven",
      "okay-mcp" at "https://okay-effects.github.io/okay-mcp/maven",
      "okay-datalog" at "https://okay-effects.github.io/okay-datalog/maven",
      "okay-calc" at "https://okay-effects.github.io/okay-calc/maven",
      "okay-frames" at "https://okay-effects.github.io/okay-frames/maven"))
  .settings(jvmNative)

lazy val root = (project in file(".")).aggregate(
  ((core.componentProjects ++ mlxBackend.componentProjects ++ models.componentProjects ++ app.componentProjects ++
    llmBridge.componentProjects ++ graph.componentProjects ++ graphMcp.componentProjects ++ organs.componentProjects ++
    organsEngines.componentProjects ++ organsModel.componentProjects ++ organsDoor.componentProjects ++
    abilities.componentProjects ++ steps.componentProjects)
    .map(p => p: ProjectReference) :+ (inlay: ProjectReference) :+ (organsBench: ProjectReference)): _*)
  .settings(publish / skip := true)

/** THE JVM ALONE: `sbt "jvm/testOnly weft.steps.StepsSuite"` finds the suite in any module and links no Native program
 * (okay-mlx's `code_check` compiles and tests by it) */
lazy val jvm = project.in(file("target/jvm")).aggregate(
  Seq(core, mlxBackend, models, app, llmBridge, graph, graphMcp, organs, organsEngines, organsModel, organsDoor,
    abilities, steps).map(p => p.jvm: ProjectReference) :+ (inlay: ProjectReference) :+
    (organsBench: ProjectReference): _*)
  .settings(publish / skip := true)
