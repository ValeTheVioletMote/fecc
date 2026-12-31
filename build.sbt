scalaVersion := "3.3.6"

libraryDependencies ++= Seq(
  "org.scala-lang.modules" %% "scala-swing" % "3.0.0",
  "org.scalameta" %% "munit" % "1.0.4" % Test
)

version := "3.2.0"

assembly / mainClass := Some("FECharMaker.fecc")
Compile / run / fork := true
Test / parallelExecution := false
