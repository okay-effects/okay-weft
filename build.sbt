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

lazy val root = project.in(file(".")).aggregate(core).settings(publish / skip := true)
