import scala.sys.process._

val sjsonnetVersion = sys.env.getOrElse(
  "SJSONNET_VERSION",
  Process(Seq("git", "rev-parse", "HEAD")).!!.trim
)
cancelable in Global := true

val options = Seq("-Wconf:origin=scala.collection.compat.*:s", "-Xlint:all", "-release", "11", "-Yfuture-lazy-vals")

lazy val commonSettings = Seq(
  scalaVersion := "3.3.9",
  scalacOptions ++= options,
  javacOptions ++= Seq("--release", "11")
)

lazy val main = (project in file("sjsonnet"))
  .settings(commonSettings: _*)
  .settings(
    Test / fork := true,
    Test / javaOptions ++= Seq(
      "-Xss100m",
      "--enable-native-access=ALL-UNNAMED"
    ),
    Test / baseDirectory := (ThisBuild / baseDirectory).value,
    libraryDependencies ++= Seq(
      "com.lihaoyi" %% "fastparse" % "3.1.1",
      "com.lihaoyi" %% "pprint" % "0.9.6",
      "com.lihaoyi" %% "ujson" % "4.4.3",
      "com.lihaoyi" %% "scalatags" % "0.13.1",
      "com.lihaoyi" %% "os-lib" % "0.11.10",
      "com.lihaoyi" %% "mainargs" % "0.7.8",
      "at.yawk.lz4" % "lz4-java" % "1.16.0",
      "org.scala-lang.modules" %% "scala-collection-compat" % "2.14.0",
      "org.tukaani" % "xz" % "1.13",
      "org.yaml" % "snakeyaml" % "2.7",
      "com.google.re2j" % "re2j" % "1.9"
    ),
    libraryDependencies ++= Seq(
      "com.lihaoyi" %% "utest" % "0.9.5"
    ).map(_ % "test"),
    testFrameworks += new TestFramework("utest.runner.Framework"),
    (Compile / unmanagedSourceDirectories) := Seq(
      baseDirectory.value / "src",
      baseDirectory.value / "src-jvm",
      baseDirectory.value / "src-jvm-native"
    ),
    (Test / unmanagedSourceDirectories) := Seq(
      baseDirectory.value / "test/src",
      baseDirectory.value / "test/src-jvm",
      baseDirectory.value / "test/src-jvm-native"
    ),
    (Test / unmanagedResourceDirectories) := Seq(
      baseDirectory.value / "test/resources"
    ),
    (Compile / sourceGenerators) += Def.task {
      val file = (Compile / sourceManaged).value / "jsonnet" / "Version.scala"
      IO.write(
        file,
        s"""package sjsonnet
           |object Version{
           |  val version = "$sjsonnetVersion"
           |}
           |""".stripMargin
      )
      Seq(file)
    }.taskValue
  )
