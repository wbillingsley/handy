// shadow sbt-scalajs' crossProject and CrossType from Scala.js 0.6.x
import sbtcrossproject.CrossPlugin.autoImport.{crossProject, CrossType}

// Scala 3.9 is the current Long Term Support release line
val scalaVersionStr = "3.9.0"

lazy val commonSettings = Seq(
  organization := "com.wbillingsley",
  version := "0.11.0-SNAPSHOT",
  scalaVersion := scalaVersionStr,
  scalacOptions ++= Seq("-unchecked", "-deprecation", "-feature"),
  crossScalaVersions := Seq(scalaVersionStr),
  licenses := List(License.MIT),
  homepage := Some(uri("https://github.com/wbillingsley/handy")),
  libraryDependencies ++= Seq(
    "org.scalameta" %% "munit" % "1.3.6" % Test
  ),
  testFrameworks += new TestFramework("munit.Framework"),

  // Temporarily disable doc generation as it is currently failing with errors from the scaladoc tool.
  Compile / doc / sources := Seq()
)

// Bintray settings for publishing releases
//seq(bintrayPublishSettings:_*)

ThisBuild / publishTo := Some("Hopper snapshots" at "https://hopper.une.edu.au/artifactory/libs-snapshot-local;build.timestamp=" + new java.util.Date().getTime)

ThisBuild / pomExtra := (
  <scm>
    <url>git@github.com:wbillingsley/handy.git</url>
    <connection>scm:git:git@github.com:wbillingsley/handy.git</connection>
  </scm>
  <developers>
    <developer>
      <id>wbillingsley</id>
      <name>William Billingsley</name>
      <url>http://www.wbillingsley.com</url>
    </developer>
  </developers>
)

lazy val handy = (crossProject(JSPlatform, JVMPlatform).crossType(CrossType.Pure).in(file("handy")))
  .settings(commonSettings*)
  .settings(
    name := "handy",
  )

lazy val handyJvm = handy.jvm
lazy val handyJs = handy.js

lazy val handyReactiveStreams = (crossProject(JSPlatform, JVMPlatform).crossType(CrossType.Pure).in(file("handy-reactive-streams")))
  .dependsOn(handy)
  .settings(commonSettings*)
  .settings(
    name := "handy-reactive-streans",
    libraryDependencies += "org.reactivestreams" % "reactive-streams" % "1.0.0",
  )

/*
lazy val handyplay = project.in(file("handy-play"))
  .dependsOn(handyJvm)
  .settings(commonSettings*)
  .settings(
    name := "handy-play"
  )

lazy val handyreactivemongo = project.in(file("handy-reactivemongo"))
  .dependsOn(handyJvm, handyplay)
  .settings(commonSettings*)
  .settings(
    name := "handy-reactivemongo"
  )

lazy val handymongodbasync = project.in(file("handy-mongodb-async"))
  .dependsOn(handyJvm, handyplay)
  .settings(commonSettings*)
  .settings(
    name := "handy-mongodb-async"
  )



lazy val handyappbase = (crossProject(JSPlatform, JVMPlatform).crossType(CrossType.Pure).in(file("handy-appbase-core")))
  .dependsOn(handy)
  .settings(commonSettings*)
  .settings(
    name := "handy-appbase"
  )

lazy val handyappbaseJvm = handyappbase.jvm
lazy val handyappbaseJs = handyappbase.js

lazy val handyuser = project.in(file("handy-user"))
  .dependsOn(handyJvm, handyappbaseJvm)
  .settings(commonSettings*)
  .settings(
    name := "handy-user"
  )
*/

lazy val aggregate = project.in(file("."))
  .aggregate(
    handyJvm, handyJs, //handyplay, handyappbaseJvm, handyappbaseJs, handyuser
  )
  .settings(commonSettings*)
  .settings(
    name := "handy-aggregate"
  )
