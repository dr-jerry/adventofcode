name := "adventofcode"

version := "0.1"

scalaVersion := "3.10.1"
// cd /Users/jeroendijkmeijer/dev/adventofcode; sbt -Dbloop.export-jar-classifiers=sources -Dbloop.export-meta-build=true bloopInstall 2>&1 | tail -15; ls .bloop
// after that from palette run Metals: connect to build server, then run the main class from palette
libraryDependencies ++= Seq (

    "com.softwaremill.sttp.client4" %% "core" % "4.0.27"
//  , "com.softwaremill.sttp" %% "core" % "3.10.1"
  , "org.scalactic" %% "scalactic" % "3.2.10"
  , "org.scalatest" %% "scalatest" % "3.2.10" % "test"
)
