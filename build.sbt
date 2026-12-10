ThisBuild / scalaVersion := "2.13.15"

ThisBuild / version := "1.0"

ThisBuild / organization := "com.proyectofinal"

libraryDependencies ++= Seq(
  "com.storm-enroute" %% "scalameter" % "0.21",
  "org.scala-lang.modules" %% "scala-parallel-collections" % "1.2.0"
)
