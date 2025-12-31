name := "play-openapi"
ThisBuild / organization := "com.github.dwickern"
ThisBuild / version := "1.0-SNAPSHOT"
ThisBuild / scalaVersion := "3.7.4"

lazy val root = (project in file("."))
  .aggregate(`play-jsonschema`, `play-openapi`, example)

lazy val `play-jsonschema` = project
  .settings(
    libraryDependencies ++= Seq(
      "com.softwaremill.sttp.apispec" %% "apispec-model" % "0.11.10",
      "org.playframework" %% "play-json" % "3.0.6",
      "com.github.dwickern" %% "scala-nameof" % "5.0.0" % "provided",
      "io.swagger" % "swagger-annotations" % "1.6.16" % Optional,
      "javax.xml.bind" % "jaxb-api" % "2.3.1" % Optional,
      "jakarta.xml.bind" % "jakarta.xml.bind-api" % "4.0.4" % Optional,
      "org.scalatest" %% "scalatest" % "3.2.19" % Test,
      "org.typelevel" %% "cats-core" % "2.13.0" % Test,
      "eu.timepit" %% "refined" % "0.11.3" % Test,
      "com.networknt" % "json-schema-validator" % "3.0.0" % Test,
      "ch.qos.logback" % "logback-classic" % "1.5.23" % Test,
    ),
  )

lazy val `play-openapi` = project
  .dependsOn(`play-jsonschema`)
  .settings(
    libraryDependencies ++= Seq(
      "com.softwaremill.sttp.apispec" %% "openapi-model" % "0.11.10",
      "org.playframework" %% "play" % "3.0.10",
      "com.github.dwickern" %% "scala-nameof" % "5.0.0" % "provided",
      "io.swagger" % "swagger-annotations" % "1.6.16" % Optional,
      "org.scalatestplus.play" %% "scalatestplus-play" % "7.0.2" % Test,
      "io.swagger.parser.v3" % "swagger-parser" % "2.1.37" % Test,
    ),
  )

lazy val example = project
  .enablePlugins(PlayScala)
  .dependsOn(`play-openapi`)
  .settings(
    libraryDependencies ++= Seq(
      guice,
      "io.swagger" % "swagger-annotations" % "1.6.16",
      "org.webjars" % "swagger-ui" % "5.31.0",
      "org.scalatestplus.play" %% "scalatestplus-play" % "7.0.2" % Test,
    ),
  )
