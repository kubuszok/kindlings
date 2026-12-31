import sbt.VirtualAxis

// Dependency and Scala/platform versions for the build.
//
// This lives in `project/` (the meta-build) rather than as an anonymous `new { ... }` value in
// build.sbt: under sbt 2.0 the build definition is compiled with Scala 3, where the members of an
// anonymous refinement are only reachable via structural/reflective selection and most `versions.*`
// lookups fail to resolve. A top-level `object` in build.sbt does not work either, because sbt
// compiles top-level definitions in a `.sbt` file into a separate synthetic object that the settings
// expressions cannot see. Defining it in the meta-build makes `versions` a normal, stably-imported
// object.
object versions {
  // Versions we are publishing for.
  val scala213 = "2.13.18"
  val scala3 = "3.8.4"

  // Which versions should be cross-compiled for publishing.
  val scalas = List(scala213, scala3)
  val platforms = List(VirtualAxis.jvm, VirtualAxis.js, VirtualAxis.native)

  // Dependencies.
  val hearth = "0.4.7-119-g7b329641-SNAPSHOT"
  val kindProjector = "0.13.4"
  val avro = "1.12.2"
  val avro4s213 = "4.1.2"
  val avro4s3 = "5.0.15"
  val cats = "2.13.0"
  val circe = "0.14.17"
  // cats-derivation law tests (test-only)
  val disciplineMunit = "2.0.0"
  // circe-generic-extras (upstream oracle only): the last releases per Scala version.
  val circeGenericExtras213 = "0.14.4"
  val circeGenericExtras3 = "0.14.5-RC1"
  // circe-refined (upstream oracle only): versioned separately from circe.
  val circeRefined = "0.15.1"
  val iron = "3.4.1"
  val jsoniterScala = "2.45.0"
  val kittens = "3.5.0"
  val neotype = "0.7.2"
  val newtypeCompat = "0.1.2"
  val pureconfig = "0.17.11"
  val quicklens = "1.9.15"
  val tapir = "1.13.33"
  val refined = "0.11.4"
  val sttpApispec = "0.11.10"
  val catsEffect = "3.7.1"
  val fs2 = "3.16.0"
  // parser benchmark baselines
  val fastparse = "3.1.1"
  val parboiled2 = "2.5.1"
  val catsParse = "1.1.0"
  val parsley = "4.6.2"
  val tagging = "2.3.5"
  val scalacheck = "1.20.0"
  val scalaJavaTime = "2.7.0"
  val scalaSaxParser = "0.1.1"
  val scalaYaml = "0.3.3"
  val scalaXml = "2.5.0"
  val catsTagless = "0.16.6"
  // cats-tagless-laws suites in upstream-oracle-tests (test-only)
  val catsTaglessDisciplineMunit = "2.0.0"
  // upstream oracles for scalacheck-derivation (test-only)
  val scalacheckShapeless = "1.3.2"
  val scalacheckDerived = "0.11.0"
  val sconfig = "2.2.0"
}
