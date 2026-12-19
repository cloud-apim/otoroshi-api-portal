import Dependencies._

ThisBuild / scalaVersion     := "3.8.4"
ThisBuild / version          := "1.0.0-dev"
ThisBuild / organization     := "com.cloud-apim"
ThisBuild / organizationName := "Cloud-APIM"

// backup repository of the otoroshi releases, for the ones Maven Central did not get because of its publishing limits
ThisBuild / resolvers += "otoroshi" at "https://repository.cloud-apim.com"

lazy val root = (project in file("."))
  .settings(
    name := "otoroshi-api-portal",
    scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked"),
    libraryDependencies ++= Seq(
      "fr.maif" %% "otoroshi" % "18.3.0" % "provided",
      munit % Test
    )
  )
