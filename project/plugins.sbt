// kubuszok plugin (bundles: sbt-git, sbt-scalafmt, sbt-scoverage, sbt-commandmatrix, sbt-pgp, sbt-ide-settings, sbt-scalajs, sbt-scala-native, sbt-mima)
// On sbt 2.0 sbt-projectmatrix is built in and sbt-welcome has no sbt-2.0 build, so neither is bundled here.
addSbtPlugin("com.kubuszok" % "sbt-kubuszok" % "0.2.7")
// sbt-kubuszok 0.2.7 bundles sbt-scala-native 0.5.13; Hearth's Native artifacts are built with 0.5.14 and need it.
addSbtPlugin("org.scala-native" % "sbt-scala-native" % "0.5.14")
// benchmarks
addSbtPlugin("com.github.sbt" % "sbt-jmh" % "0.4.9")

ThisBuild / libraryDependencySchemes += "org.scala-lang.modules" %% "scala-xml" % VersionScheme.Always
