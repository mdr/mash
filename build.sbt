name := "mash"

organization := "com.github.mdr"

version := "0.0.9-SNAPSHOT"

maintainer := "Matt Russell <MattRussellUK@gmail.com>"

packageSummary := "Mash Object Shell"

packageDescription := "An object shell"

scalaVersion := "2.12.20"

scalacOptions += "-deprecation"

scalacOptions += "-feature"

libraryDependencies ++= Seq(
  "org.scalatest" %% "scalatest" % "3.0.9" % Test,
  "junit" % "junit" % "4.13.2" % Test)

libraryDependencies ++= Seq(
  "commons-io" % "commons-io" % "2.5",
  "org.apache.commons" % "commons-lang3" % "3.6",
  "org.apache.commons" % "commons-text" % "1.1",
  "org.apache.commons" % "commons-csv" % "1.4",
  "com.github.jnr" % "jnr-posix" % "3.1.20",
  "org.apache.ant" % "ant" % "1.10.1",
  "org.ocpsoft.prettytime" % "prettytime" % "4.0.1.Final",
  "jline" % "jline" % "2.14.5",
  "com.ibm.icu" % "icu4j" % "59.1",
  "com.googlecode.lanterna" % "lanterna" % "3.0.0-rc1",
  "com.google.code.gson" % "gson" % "2.8.1",
  "com.fatboyindustrial.gson-javatime-serialisers" % "gson-javatime-serialisers" % "1.1.1",
  "org.eclipse.jgit" % "org.eclipse.jgit" % "4.8.0.201706111038-r",
  "org.slf4j" % "slf4j-nop" % "2.0.16" /* suppress logging from jgit */,
  "com.github.oshi" % "oshi-core" % "6.6.5",
  "org.scala-lang.modules" %% "scala-xml" % "1.0.6",
  "org.apache.commons" % "commons-math3" % "3.6.1",
  "org.apache.httpcomponents" % "httpclient" % "4.5.2", // 4.5.3 has bug HTTPCLIENT-1863
  "com.joestelmach" % "natty" % "0.13",
  "net.grey-panther" % "natural-comparator" % "1.1",
  "org.json" % "json" % "20170516")

// == Misc ====================================================================================

Compile / run / mainClass := Some("com.github.mdr.mash.Main")

assembly / mainClass := (Compile / run / mainClass).value

assembly / assemblyJarName := s"mash-${version.value}.jar"

// javaOptions ++= Seq("-Xdebug", "-Xrunjdwp:transport=dt_socket,server=y,suspend=y,address=5005")

// Fork mode:

// run / fork := true

// run / connectInput := true

// outputStrategy := Some(StdoutOutput)

enablePlugins(BuildInfoPlugin)

buildInfoKeys := Seq[BuildInfoKey](version, "commit" -> { git.gitHeadCommit.value })

buildInfoPackage := "com.github.mdr.mash.build"

// == Test ===================================================================================

Test / fork := true

testFrameworks := Seq(TestFrameworks.ScalaTest)

Test / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-oDFT") // T => show reminder of failed tests with short stack trace


// Packaging

enablePlugins(JavaAppPackaging)

Debian / debianPackageDependencies ++= Seq("default-jre")

// Several dependencies ship their own module-info.class (Java module descriptors), which a fat jar doesn't need
assembly / assemblyMergeStrategy := {
  case PathList(ps @ _*) if ps.last == "module-info.class" => MergeStrategy.discard
  case x =>
    val oldStrategy = (assembly / assemblyMergeStrategy).value
    oldStrategy(x)
}
