import scala.sys.process.*

// shadow sbt-scalajs' crossProject and CrossType from Scala.js 0.6.x
import sbtcrossproject.CrossPlugin.autoImport.{crossProject, CrossType}

// The release stream we're working towards. Releases themselves are versioned by git tag (e.g. v0.12.0) via
// sbt-dynver; untagged commits on master are published as this version with a -SNAPSHOT suffix.
val versionStr = "0.12.0"

// Scala 3.9 is the current Long Term Support release line
val scalaVersionStr = "3.9.0"

inThisBuild(List(
  organization := "com.wbillingsley",
  description := "Composable, possibly-asynchronous references (Ref, RefOpt, RefMany) and lazy tasks, for Scala and Scala.js",
  homepage := Some(url("https://www.wbillingsley.com/handy")),
  licenses := List(License.MIT),
  developers := List(
    Developer(
      "wbillingsley",
      "William Billingsley",
      "wbillingsley@cantab.net",
      url("https://www.wbillingsley.com")
    )
  )
))

// sbt-dynver would make untagged builds e.g. 0.12.0+4-ebbe4bc-SNAPSHOT (a fresh version per commit).
// Instead, publish snapshots of the stream we're working on as a single, regularly updated 0.12.0-SNAPSHOT.
// Tagged builds keep the version from the tag.
ThisBuild / version := {
  val dynamic = (ThisBuild / version).value
  if dynamic.endsWith("-SNAPSHOT") then s"$versionStr-SNAPSHOT" else dynamic
}

lazy val commonSettings = Seq(
  scalaVersion := scalaVersionStr,
  scalacOptions ++= Seq("-unchecked", "-deprecation", "-feature"),
  libraryDependencies ++= Seq(
    "org.scalameta" %% "munit" % "1.3.6" % Test
  ),
  testFrameworks += new TestFramework("munit.Framework"),
)

lazy val handy = (crossProject(JSPlatform, JVMPlatform).crossType(CrossType.Pure).in(file("handy")))
  .settings(commonSettings*)
  .settings(
    name := "handy",
  )

lazy val handyJvm = handy.jvm
lazy val handyJs = handy.js


val deployFast = taskKey[Unit]("Bundles the fastLinkJS output with webpack into docs/packed/packed.js")
val deployFull = taskKey[Unit]("Bundles the fullLinkJS output with webpack into docs/packed/packed.js")

/**
  * The documentation site, built with Doctacular (from veautiful). Its examples run handy in the browser, so they
  * must compile against the current code.
  */
lazy val docs = project.in(file("docs"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(handyJs)
  .settings(commonSettings*)
  .settings(
    name := "handy-docs",

    // Don't publish the documentation site to Maven Central
    publish / skip := true,

    resolvers += Resolver.sonatypeCentralSnapshots,
    libraryDependencies += "com.wbillingsley" %% "doctacular" % "0.4.0-SNAPSHOT",

    scalaJSUseMainModuleInitializer := true,

    // At the moment in Scala.js, ESModule would cause Closure minimisation to get turned off.
    scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.CommonJSModule) },

    // These run webpack each time, so they mustn't be cached (sbt 2 caches tasks by default).
    // The linker output lives under the unified target/out/... tree in sbt 2, so ask sbt where it is.
    deployFast := Def.uncached {
      val _ = (Compile / fastLinkJS).value
      runWebpack((Compile / fastLinkJS / scalaJSLinkerOutputDirectory).value / "main.js", "development")
    },

    deployFull := Def.uncached {
      val _ = (Compile / fullLinkJS).value
      runWebpack((Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value / "main.js", "production")
    }
  )

/** Bundles the linked Scala.js output with webpack, from the docs directory */
def runWebpack(entry: File, mode: String): Unit = {
  val exit = Process(
    Seq("npx", "webpack", "--config", "webpack.config.js", "--env", s"entry=${entry.getAbsolutePath}", "--env", s"mode=$mode"),
    Some(new java.io.File("docs"))
  ).!
  if exit != 0 then throw new MessageOnlyException(s"webpack failed with exit code $exit")
}

// The root/aggregate project. (In sbt 2, settings written bare in build.sbt apply to *every* subproject,
// so "don't publish" has to be set here rather than at the top level.)
lazy val aggregate = project.in(file("."))
  .aggregate(handyJvm, handyJs, docs)
  .settings(
    name := "handy-aggregate",
    publish / skip := true,
  )
