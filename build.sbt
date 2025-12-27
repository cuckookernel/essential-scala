ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.3.5"

// ThisBuild / scalacOptions += "-P:kind-projector:underscore-placeholders"
// ThisBuild / scalacOptions += "-Xsource:3"

val catsVersion = "2.13.0"

//val dep: ModuleID = "org.typelevel" %% "cats-core" % catsVersion

lazy val root = (project in file("."))
  .settings(
    name := "essential-scala"
  )
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core" % catsVersion,
      "org.typelevel" %% "cats-free" % catsVersion,
      "org.typelevel" %% "cats-laws" % catsVersion,
      "org.typelevel" %% "cats-effect" % "3.5.0",
      "org.typelevel" %% "log4cats-slf4j" % "2.6.0"


    )
  )