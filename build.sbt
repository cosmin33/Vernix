ThisBuild / scalaVersion     := "3.7.2"
ThisBuild / version          := "0.1.0-SNAPSHOT"

// Only aggregates the platforms; `src` is compiled by `vernix.jvm` and `vernix.js`.
lazy val root = (project in file("."))
  .aggregate(vernix.jvm, vernix.js)
  .settings(
    name := "Vernix-root",
    publish / skip := true,
    Compile / unmanagedSourceDirectories := Nil,
    Test / unmanagedSourceDirectories := Nil
  )

lazy val vernix = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Pure)
  .in(file("."))
  .settings(
    name := "Vernix",
    libraryDependencies ++= Seq(
      "dev.zio" %%% "zio" % "2.1.17",
      "dev.zio" %%% "zio-test" % "2.1.11" % Test,
      "dev.zio" %%% "zio-test-sbt" % "2.1.11" % Test,
      "dev.zio" %%% "zio-interop-cats" % "23.1.0.5",
      "org.typelevel" %%% "cats-core" % "2.9.0",
			"org.typelevel" %%% "cats-mtl" % "1.6.0",
      "org.typelevel" %%% "spire" % "0.18.0",
      "nl.vroste" %%% "rezilience" % "0.10.4",
      "com.lihaoyi" %%% "fastparse" % "3.1.1",
      "io.circe" %%% "circe-core" % "0.14.10",
    ),
    testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")
  )
  .jvmSettings(
    libraryDependencies += "dev.zio" %% "zio-http" % "3.0.1"
  )
