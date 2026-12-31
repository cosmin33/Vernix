ThisBuild / scalaVersion     := "3.7.2"
ThisBuild / version          := "0.2.0"
ThisBuild / organization     := "io.github.cosmin33"
ThisBuild / description      := "Interpreter for a scala-like mini programming language"
ThisBuild / licenses         := List("MIT" -> url("http://opensource.org/licenses/MIT"))
ThisBuild / homepage         := Some(url("https://github.com/cosmin33/Vernix"))
ThisBuild / scmInfo          := Some(ScmInfo(url("https://github.com/cosmin33/Vernix"), "scm:git@github.com:cosmin33/Vernix.git"))
ThisBuild / developers       := List(Developer("cosmin33", "Cosmo", "3cosmo@gmail.com", url("https://github.com/cosmin33")))
ThisBuild / publishTo        := localStaging.value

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
      "com.lihaoyi" %%% "fastparse" % "3.1.1",
      "io.circe" %%% "circe-core" % "0.14.10",
    ),
    testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework")
  )
