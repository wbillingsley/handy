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

lazy val aggregate = project.in(file("."))
  .aggregate(
    handyJvm, handyJs,
  )
  .settings(commonSettings*)
  .settings(
    name := "handy-aggregate"
  )
