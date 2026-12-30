import commandmatrix.extra.*
import kubuszok.sbt._
import kubuszok.sbt.KubuszokPlugin.autoImport._
import com.typesafe.tools.mima.core.*
import com.typesafe.tools.mima.core.ProblemFilters.*

// Versions: see `project/Versions.scala` (the `versions` object lives in the meta-build so that its
// members resolve under sbt 2.0 / Scala 3 — see the comment there).

val dev = new DevProperties(
  scala213 = Some(versions.scala213),
  scala3 = Some(versions.scala3),
  platforms = versions.platforms
)

val logCrossQuotes = dev.prop("log.cross-quotes") match {
  case Some("true")    => true
  case Some("false")   => false
  case Some(otherwise) => otherwise
  case None            => !isCI
}

// Common settings:

// The hearth-cross-quotes:
//  - on Scala 2 are macros (defined for all platforms)
//  - and on Scala 3 are plugins (defined only for JVM).
val useCrossQuotes = versions.scalas.flatMap { scalaVersion =>
  foldVersion(scalaVersion)(
    for2_13 = List(
      // Enable logging from cross-quotes.
      MatrixAction
        .ForScala(_.isScala2)
        .Configure(_.settings(scalacOptions += s"-Xmacro-settings:hearth.cross-quotes.logging=$logCrossQuotes"))
    ),
    for3 = List(
      MatrixAction
        .ForScala(_.isScala3)
        .Configure(
          _.settings(
            libraryDependencies += compilerPlugin("com.kubuszok" %% "hearth-cross-quotes" % versions.hearth),
            scalacOptions ++=
              Seq(
                // Enable logging from cross-quotes.
                s"-P:hearth.cross-quotes:logging=$logCrossQuotes"
              )
          )
        )
    )
  )
}

// Scala Native 0.5.14 shrank the object header in multithreaded binaries (compact object headers), but
// jsoniter-scala (up to 2.45.0) computes the address of array elements with the old header size: its writer then
// writes at the wrong offsets and produces corrupted JSON. Link with the previous header layout until jsoniter-scala
// reads `LinktimeInfo.isCompactObjectHeadersEnabled`. The switch is read by the Scala Native linker running in sbt.
Global / onLoad := (Global / onLoad).value.andThen { state =>
  sys.props.getOrElseUpdate("scalanative.internal.compactObjectHeaders", "false")
  state
}

// On Scala Native, scalacheck 1.19.0 still depends on `test-interface_native0.5` 0.5.8 while the
// rest of the build (hearth, scala-native 0.5.14) pulls 0.5.12; the two are binary-compatible but
// sbt's strict eviction check fails the `update` task. Downgrade the eviction error to a warning on
// the native rows only (JVM/JS keep the strict check).
val nativeEvictionWarn = List(
  MatrixAction
    .ForPlatform(VirtualAxis.native)
    .Configure(_.settings(evictionErrorLevel := Level.Warn))
)

// Binary-compatibility check against the last release (every version is Hearth-based, so it is an
// apples-to-apples baseline), so a version we are preparing cannot break users. Kindlings' public surface is
// macro providers/traits users mix into their bundles, so the same nested-vs-top-level rule as Hearth applies
// (see docs/contributing/binary-compatibility-and-mixins.md in hearth): only members added inside a NESTED
// scope may be filtered here, each with a justification. Bump this on every release.
//
// Binary-compatibility baseline. 0.4.0 deliberately broke binary compatibility with 0.3.x (it dropped the deprecated
// 0.3.x forwarders, see kubuszok/kindlings#277); later releases are checked against the one before them.
val mimaPreviousVersion: Option[String] = Some("0.4.2")

// Published modules first released AFTER `mimaPreviousVersion` - there is no baseline artifact to compare against yet.
// Remove an entry once `mimaPreviousVersion` is bumped to a release that contains the module.
val modulesWithoutMimaBaseline = Set.empty[String]

val mimaSettings = Seq(
  // Applied to every module via `settings`, but only PUBLISHED, JVM cells get a baseline. MiMa is scoped to JVM (some
  // published modules are JVM-only, so per-module JS/Native baselines are uneven); binary compatibility is derived
  // from the same sources, so JVM catches API-level breaks.
  mimaPreviousArtifacts := {
    // `.?` because `settings` is also applied to the non-matrix `root` project, where `virtualAxes`/`projectType`
    // are undefined; those default to "not published / not JVM" and get no baseline.
    val isPublished = projectType.?.value.contains(ProjectType.ScalaLibrary)
    val isJvm = virtualAxes.?.value.exists(_.contains(VirtualAxis.jvm))
    val hasBaseline = !modulesWithoutMimaBaseline(moduleName.value)
    mimaPreviousVersion match {
      case Some(previous) if isPublished && isJvm && hasBaseline =>
        Set((organization.value % moduleName.value % previous).cross(crossVersion.value))
      case _ => Set.empty[ModuleID]
    }
  },
  mimaFailOnNoPrevious :=
    mimaPreviousVersion.isDefined &&
      projectType.?.value.contains(ProjectType.ScalaLibrary) &&
      virtualAxes.?.value.exists(_.contains(VirtualAxis.jvm)) &&
      !modulesWithoutMimaBaseline(moduleName.value),
  mimaBinaryIssueFilters ++= Seq(
    // Everything under a `*.compiletime.*` package - the per-module `<module>.internal.compiletime.*` macro
    // implementations and the shared `hearth.kindlings.derivation.compiletime.*` (e.g. the `DerivationPolicy`
    // trait) - is macro-implementation detail, never part of the published API. Users call the public derivation
    // entry points, not `*.compiletime.*`.
    ProblemFilters.exclude[Problem]("hearth.kindlings.*compiletime*")
  )
)

val settings = Seq(
  scalacOptions ++= foldVersion(scalaVersion.value)(
    for3 = Seq(
      // format: off
      "-encoding", "UTF-8",
      "-release", "17",
      "-rewrite",
      "-source", "3.3-migration",
      // format: on
      "-unchecked",
      "-deprecation",
      "-explain",
      "-explain-cyclic",
      "-explain-types",
      "-feature",
      "-no-indent",
      "-language:postfixOps", // "for >>"
      "-language:implicitConversions", // hearth Type.Lazy[A] => Type[A] unwrapping at use-sites
      "-Wconf:msg=Unreachable case:s", // suppress fake (?) errors in internal.compiletime
      "-Wconf:msg=Missing symbol position:s", // suppress warning https://github.com/scala/scala3/issues/21672
      "-Werror",
      "-Wnonunit-statement",
      // "-Wunused:imports", // import x.Underlying as X is marked as unused even though it is! probably one of https://github.com/scala/scala3/issues/: #18564, #19252, #19657, #19912
      "-Wunused:privates",
      "-Wunused:locals",
      "-Wunused:explicits",
      "-Wunused:implicits",
      "-Wunused:params",
      "-Wvalue-discard",
      "-Xcheck-macros",
      "-Xkind-projector:underscores"
    ),
    for2_13 = Seq(
      // format: off
      "-encoding", "UTF-8",
      "-release", "11",
      // format: on
      "-unchecked",
      "-deprecation",
      "-explaintypes",
      "-feature",
      "-language:higherKinds",
      "-language:implicitConversions", // hearth Type.Lazy[A] => Type[A] unwrapping at use-sites
      "-Wconf:cat=scala3-migration:s", // silence mainly issues with -Xsource:3 and private case class constructors
      "-Wconf:cat=deprecation&origin=hearth.*:s", // we want to be able to deprecate APIs and test them while they're deprecated
      "-Wconf:msg=The outer reference in this type test cannot be checked at run time:s", // suppress fake(?) errors in internal.compiletime (adding origin breaks this suppression)
      "-Wconf:msg=discarding unmoored doc comment:s", // silence errors when scaladoc cannot comprehend nested vals
      "-Wconf:msg=Could not find any member to link for:s", // since errors when scaladoc cannot link to stdlib types or nested types
      "-Wconf:msg=Variable .+ undefined in comment for:s", // silence errors when there we're showing a buggy Expr in scaladoc comment
      "-Wconf:msg=a type was inferred to be kind-polymorphic `Nothing` to conform to:s", // silence warn that appeared after updating to Scala 2.13.17
      "-Wunused:patvars",
      "-Xfatal-warnings",
      "-Xlint:adapted-args",
      "-Xlint:delayedinit-select",
      "-Xlint:doc-detached",
      "-Xlint:inaccessible",
      "-Xlint:infer-any",
      "-Xlint:nullary-unit",
      "-Xlint:option-implicit",
      "-Xlint:package-object-classes",
      "-Xlint:poly-implicit-overload",
      "-Xlint:private-shadow",
      "-Xlint:stars-align",
      "-Xlint:type-parameter-shadow",
      "-Xsource:3",
      "-Yrangepos",
      "-Ywarn-dead-code",
      "-Ywarn-numeric-widen",
      "-Ywarn-unused:locals",
      // "-Ywarn-unused:imports", // with -Ywarn-macros:after below, an import that only feeds a macro (e.g. the
      // package-object `.modify` DSL in BareImportSpec) is flagged unused because Hearth fully-qualifies references in
      // the expanded tree (hearth#320, a correctness fix for cross-unit quotes) — same used-but-flagged-unused class
      // that already made us drop `-Wunused:imports` on Scala 3 (see the Scala 3 options above).
      "-Ywarn-macros:after",
      "-Xsource-features:eta-expand-always", // silence warn that appears since 2.13.17
      "-Ytasty-reader"
    )
  ),
  // Unused-import linting stays off for main sources (see the comments above), but test sources do not use the
  // `import x.Underlying as X` macro idiom, so there every unused import is an error. The Scala 3 suppressions below
  // are each a PROVEN false positive (removing the import breaks compilation or the test's purpose), see
  // docs/research/unused-imports-in-tests.md - add a file here only with the same kind of evidence.
  Test / scalacOptions ++= foldVersion(scalaVersion.value)(
    for3 = Seq(
      "-Wunused:imports",
      // implicits summoned only by a macro expansion (`LogGeneration` markers, opaque-type givens)
      "-Wconf:src=.*/GenerationLoggingSpec\\.scala&msg=unused import:s",
      "-Wconf:src=.*/AvroScala3Spec\\.scala&msg=unused import:s",
      // wildcard used only in a type alias (`List[Int] :| MinLength[2]`)
      "-Wconf:src=.*/IronParserSpec\\.scala&msg=unused import:s",
      // Scala 2 macro-annotation imports (`@newtype`) in a source shared with Scala 3
      "-Wconf:src=.*/newtypeExamples\\.scala&msg=unused import:s"
    ),
    for2_13 = Seq("-Ywarn-unused:imports")
  )
) ++ mimaSettings

val dependencies = Seq(
  libraryDependencies ++= Seq(
    "com.kubuszok" %% "hearth" % versions.hearth,
    "com.kubuszok" %% "hearth-munit" % versions.hearth % Test
  ),
  libraryDependencies ++= foldVersion(scalaVersion.value)(
    for3 = Seq.empty,
    for2_13 = Seq(
      // The macros refer to `scala.reflect.macros`, which Hearth does not bring (it is on the compiler's classpath).
      "org.scala-lang" % "scala-reflect" % scalaVersion.value % Provided,
      compilerPlugin("org.typelevel" % "kind-projector" % versions.kindProjector cross CrossVersion.full)
    )
  ),
  resolvers += Resolver.mavenLocal
)

val publishSettings = Seq(
  organization := "com.kubuszok",
  homepage := Some(url("https://kindlings.readthedocs.io")),
  organizationHomepage := Some(url("https://kubuszok.com")),
  licenses := Seq("Apache-2.0" -> url("https://www.apache.org/licenses/LICENSE-2.0")),
  scmInfo := Some(
    ScmInfo(
      url("https://github.com/kubuszok/kindlings/"),
      "scm:git:git@github.com:kubuszok/kindlings.git"
    )
  ),
  startYear := Some(2026),
  developers := List(
    Developer("MateuszKubuszok", "Mateusz Kubuszok", "", url("https://kubuszok.com"))
  ),
  pomExtra := (
    <issueManagement>
      <system>GitHub issues</system>
      <url>https://github.com/kubuszok/kindlings/issues</url>
    </issueManagement>
  ),
  projectType := ProjectType.ScalaLibrary
)

// `@hearth.CrossMacroBundle`, `@hearth.CrossMacro` (generated macro entry points) and `@hearth.GenerateCtor` (generated type
// constructor evidences) are macro annotations on Scala 2: the modules declaring them need -Ymacro-annotations.
// Only main sources define entry points. Tests are compiled without the flag, because with it scalac resolves a local
// case class that shadows a local case class of an enclosing block to the outer one.
val hearthMacroAnnotations = Seq(
  Compile / scalacOptions ++= foldVersion(scalaVersion.value)(for3 = Seq.empty, for2_13 = Seq("-Ymacro-annotations")),
  Test / scalacOptions -= "-Ymacro-annotations"
)

val noPublishSettings =
  Seq(projectType := ProjectType.NonPublished)

// Modules

// Command generation

lazy val aliases = new Aliases(
  published = Seq(
    derivationCommons,
    macroCommons,
    fastShowPretty,
    circeDerivation,
    jsoniterDerivation,
    jsoniterJson,
    ubjsonDerivation,
    yamlDerivation,
    jsonSchemaConfigMacroProviders,
    tapirSchemaDerivation,
    refinedIntegration,
    ironIntegration,
    neotypeIntegration,
    newtypeIntegration,
    xmlDerivation,
    catsDerivation,
    catsTaglessDerivation,
    scalacheckDerivation,
    catsIntegration,
    sconfigDerivation,
    diffDerivation,
    avroDerivation,
    pureconfigDerivation,
    di,
    diCats,
    mock,
    tapirOpenapiJsoniter,
    optics,
    parser,
    parserCatsEffect,
    parserFs2
  ),
  testOnly = Seq(integrationTests, derivationPolicyTests, upstreamOracleTests, explicitNullsTests),
  compileOnly = Seq(benchmarks)
) {
  // Run MiMa as part of CI on JVM only (some published modules are JVM-only; MiMa is scoped to JVM accordingly).
  override def ci(platform: String, scalaBinary: String): String = {
    val base = super.ci(platform, scalaBinary)
    if (platform != "JVM") base
    else {
      val reports = projectIds(published, platform, scalaBinary).map(id => s"$id/mimaReportBinaryIssues")
      if (reports.nonEmpty) s"$base ; ${reports.mkString(" ; ")}" else base
    }
  }
}

// `ci-<platform>-<scala>` (invoked by the CI workflow) and `test-<platform>-<scala>` command aliases, plus
// `publish-local-for-tests`: `docs/Justfile` (`just test-snippets`, run in CI) calls
// `sbt --client "publish-local-for-tests"` to publishLocal every JVM 2.13 + 3 artifact before running the
// documentation snippets. On sbt 2 the aliases use `<module>/testFull` and `ci` also runs `<module>/doc`.
lazy val commandAliases: Seq[Def.Setting[?]] =
  aliases.commandAliases(publishLocalForTestsFilter = Some((_, platform) => platform == "JVM"))

lazy val root = project
  .in(file("."))
  .enablePlugins(KubuszokRootPlugin)
  .settings(settings)
  .settings(publishSettings)
  .settings(noPublishSettings)
  .aggregate(derivationCommons.projectRefs *)
  .aggregate(macroCommons.projectRefs *)
  .aggregate(fastShowPretty.projectRefs *)
  .aggregate(circeDerivation.projectRefs *)
  .aggregate(jsoniterDerivation.projectRefs *)
  .aggregate(jsoniterJson.projectRefs *)
  .aggregate(ubjsonDerivation.projectRefs *)
  .aggregate(yamlDerivation.projectRefs *)
  .aggregate(avroDerivation.projectRefs *)
  .aggregate(pureconfigDerivation.projectRefs *)
  .aggregate(sconfigDerivation.projectRefs *)
  .aggregate(jsonSchemaConfigMacroProviders.projectRefs *)
  .aggregate(tapirSchemaDerivation.projectRefs *)
  .aggregate(refinedIntegration.projectRefs *)
  .aggregate(ironIntegration.projectRefs *)
  .aggregate(neotypeIntegration.projectRefs *)
  .aggregate(newtypeIntegration.projectRefs *)
  .aggregate(xmlDerivation.projectRefs *)
  .aggregate(catsDerivation.projectRefs *)
  .aggregate(catsTaglessDerivation.projectRefs *)
  .aggregate(scalacheckDerivation.projectRefs *)
  .aggregate(catsIntegration.projectRefs *)
  .aggregate(diffDerivation.projectRefs *)
  .aggregate(di.projectRefs *)
  .aggregate(diCats.projectRefs *)
  .aggregate(mock.projectRefs *)
  .aggregate(optics.projectRefs *)
  .aggregate(parser.projectRefs *)
  .aggregate(parserCatsEffect.projectRefs *)
  .aggregate(parserFs2.projectRefs *)
  .aggregate(tapirOpenapiJsoniter.projectRefs *)
  .aggregate(integrationTests.projectRefs *)
  .aggregate(derivationPolicyTests.projectRefs *)
  .aggregate(explicitNullsTests.projectRefs *)
  .aggregate(upstreamOracleTests.projectRefs *)
  .aggregate(benchmarks.projectRefs *)
  .settings(
    moduleName := "kindlings",
    name := "kindlings",
    description := "Build setup for Kindlings modules"
  )
  .settings(commandAliases *)

lazy val diffDerivation = projectMatrix
  .in(file("diff-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons)
  .settings(
    moduleName := "kindlings-diff-derivation",
    name := "kindlings-diff-derivation",
    description := "Structural Diff type class derivation using Myers algorithm with Hearth macros"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)

lazy val di = projectMatrix
  .in(file("di"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(macroCommons)
  .settings(
    moduleName := "kindlings-di",
    name := "kindlings-di",
    description := "Compile-time dependency injection (macwire-style) using Hearth's enclosingScope"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies += "com.softwaremill.common" %% "tagging" % versions.tagging,
    // macwire's @javax.inject.Inject test cases (a JVM-only artifact)
    libraryDependencies ++= {
      if (virtualAxes.value.contains(VirtualAxis.jvm)) Seq("javax.inject" % "javax.inject" % "1" % Test)
      else Nil
    }
  )

lazy val diCats = projectMatrix
  .in(file("di-cats"))
  // JVM + JS + Native (cats-effect publishes Scala Native 0.5 artifacts since 3.7.0).
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(di, macroCommons)
  .settings(
    moduleName := "kindlings-di-cats",
    name := "kindlings-di-cats",
    description := "F-agnostic Cats-Effect Resource[F, _] dependency injection wiring using Hearth"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-effect" % versions.catsEffect
    )
  )

lazy val optics = projectMatrix
  .in(file("optics"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  // cats-integration is a TEST dependency only: its `IsCollection`/`IsMap` providers are loaded from the classpath by
  // `loadStandardExtensions`, demonstrating that `.each` lights up over cats `NonEmpty*` purely because the provider
  // jar is present — no optics-specific cats code (see `CatsEachSpec`).
  .dependsOn(macroCommons)
  .dependsOn(catsIntegration % Test)
  .settings(
    moduleName := "kindlings-optics",
    name := "kindlings-optics",
    description := "Quicklens-style optics/lenses (modify/setTo) reimplemented using Hearth"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)

// Yacc-style BNF grammars embedded in Scala: `grammar[Result, F] { g => ... }` is compiled by a macro into LALR(1)
// tables and a lexer DFA (with compile-time conflict diagnostics); the engine runs the tables with a resumable,
// stack-safe LR machine. Built-in engines for Scala's own effects (Id, Option, Try, Either, Future) live here; other
// runtimes plug in via a `ParserEngine[F]` instance from their own modules.
lazy val parser = projectMatrix
  .in(file("parser"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  // cats-integration is a TEST dependency only: its `IsCollection` providers are loaded from the classpath, so
  // repetitions can be collected with `.as[NonEmptyList[A]]` purely because the provider jar is present.
  .dependsOn(catsIntegration % Test)
  .settings(
    moduleName := "kindlings-parser",
    name := "kindlings-parser",
    description := "Yacc-style BNF grammars compiled at compile time into LALR(1) parsers, using Hearth"
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)

// Cats Effect runtime for `kindlings-parser`: a `ParserEngine[F]` for any `Async[F]`/`Sync[F]` that fuses each
// effectful action's bind with the next parsing segment, cedes every `budget` steps and reads input with `blocking`.
lazy val parserCatsEffect = projectMatrix
  .in(file("parser-cats-effect"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(parser)
  .settings(
    moduleName := "kindlings-parser-cats-effect",
    name := "kindlings-parser-cats-effect",
    description := "Cats Effect engine for kindlings-parser grammars"
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-effect" % versions.catsEffect
    )
  )

// fs2 integration for `kindlings-parser`: `Pipe`s feeding stream chunks into a push machine (bounded memory), with
// effectful actions evaluated in the stream's effect.
lazy val parserFs2 = projectMatrix
  .in(file("parser-fs2"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(parser)
  .dependsOn(parserCatsEffect % Test)
  .settings(
    moduleName := "kindlings-parser-fs2",
    name := "kindlings-parser-fs2",
    description := "fs2 stream pipes for kindlings-parser grammars"
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "co.fs2" %% "fs2-core" % versions.fs2
    )
  )

lazy val mock = projectMatrix
  .in(file("mock"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(macroCommons)
  .settings(
    moduleName := "kindlings-mock",
    name := "kindlings-mock",
    description := "Pure-macro mocking framework (scalamock-style) using Hearth's AnonymousInstance"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)

// The pure jsoniter codecs for the sttp-apispec OpenAPI model are cross-platform (JVM/JS/Native).
// The production tapir bridge (endpoints -> OpenAPI -> jsoniter JSON, circe-free) depends on
// `tapir-openapi-docs`, which is published for JVM + JS but NOT Scala Native; it is compiled from an
// extra `src/main/scala-tapir` source directory on those two platforms only. `openapi-circe` /
// `tapir-json-circe` (the test-only circe cross-check) are JVM-only.
val tapirOpenapiJsoniterPlatformDeps =
  List(VirtualAxis.jvm, VirtualAxis.js).map { platform =>
    MatrixAction.ForPlatform(platform).Configure { project =>
      project.settings(
        libraryDependencies += "com.softwaremill.sttp.tapir" %% "tapir-openapi-docs" % versions.tapir,
        Compile / unmanagedSourceDirectories += (Compile / sourceDirectory).value / "scala-tapir"
      )
    }
  } ++ List(
    MatrixAction.ForPlatform(VirtualAxis.jvm).Configure { project =>
      project.settings(
        libraryDependencies ++= Seq(
          "com.softwaremill.sttp.tapir" %% "tapir-json-circe" % versions.tapir % Test,
          "com.softwaremill.sttp.apispec" %% "openapi-circe" % versions.sttpApispec % Test
        )
      )
    }
  )

lazy val tapirOpenapiJsoniter = projectMatrix
  .in(file("tapir-openapi-jsoniter"))
  .someVariations(versions.scalas, versions.platforms)(
    (dev.only1VersionInIDE ++ tapirOpenapiJsoniterPlatformDeps ++ nativeEvictionWarn) *
  )
  .dependsOn(jsoniterJson, jsoniterDerivation)
  // end-to-end tests: KindlingsSchema (derived with a JsoniterConfig) -> JSON Schema -> JSON
  .dependsOn(tapirSchemaDerivation % Test)
  .settings(
    moduleName := "kindlings-tapir-openapi-jsoniter",
    name := "kindlings-tapir-openapi-jsoniter",
    description := "Circe-free jsoniter-scala serialization of tapir-generated OpenAPI (sttp-apispec model)"
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "com.softwaremill.sttp.apispec" %% "openapi-model" % versions.sttpApispec
    )
  )

lazy val fastShowPretty = projectMatrix
  .in(file("fast-show-pretty"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons)
  .settings(
    moduleName := "kindlings-fast-show-pretty",
    name := "kindlings-fast-show-pretty",
    description := "Fast Show Pretty type class demonstrating how to use Hearth to implement a type class derivation"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)

lazy val circeDerivation = projectMatrix
  .in(file("circe-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons, jsonSchemaConfigMacroProviders)
  .settings(
    moduleName := "kindlings-circe-derivation",
    name := "kindlings-circe-derivation",
    description := "Circe Encoder/Decoder derivation using Hearth macros",
    macroExtensionTraits := Seq("hearth.kindlings.jsonschemaconfigs.JsonSchemaConfigExtension")
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "io.circe" %% "circe-core" % versions.circe,
      "io.circe" %% "circe-parser" % versions.circe % Test
    ),
    // The Scala 2 @JsonCodec / @ConfiguredJsonCodec macro annotations are only recognized (definition) and expanded
    // (use) with -Ymacro-annotations, also in the tests that use them.
    Test / scalacOptions ++= (if (scalaVersion.value.startsWith("2.")) Seq("-Ymacro-annotations") else Nil)
  )

lazy val jsoniterDerivation = projectMatrix
  .in(file("jsoniter-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons, jsonSchemaConfigMacroProviders)
  .settings(
    moduleName := "kindlings-jsoniter-derivation",
    name := "kindlings-jsoniter-derivation",
    description := "Jsoniter Scala JsonValueCodec derivation using Hearth macros",
    macroExtensionTraits := Seq("hearth.kindlings.jsonschemaconfigs.JsonSchemaConfigExtension")
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-core" % versions.jsoniterScala
    )
  )
  .settings(
    Test / scalacOptions ++= {
      if (scalaBinaryVersion.value == "3")
        Seq(
          "-Xmacro-settings:hearth.mioBenchmarkScopes=true",
          s"-Xmacro-settings:hearth.mioBenchmarkFlameGraphDir=${crossTarget.value / "flame-graphs"}"
        )
      else Seq.empty
    }
  )

lazy val jsoniterJson = projectMatrix
  .in(file("jsoniter-json"))
  .someVariations(versions.scalas, versions.platforms)((dev.only1VersionInIDE ++ nativeEvictionWarn) *)
  .settings(
    moduleName := "kindlings-jsoniter-json",
    name := "kindlings-jsoniter-json",
    description := "Minimal JSON AST with optics and JsonValueCodec for jsoniter-scala"
  )
  .settings(settings *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-core" % versions.jsoniterScala,
      "com.kubuszok" %% "hearth-munit" % versions.hearth % Test
    ),
    libraryDependencies ++= foldVersion(scalaVersion.value)(
      for3 = Seq.empty,
      for2_13 = Seq(
        compilerPlugin("org.typelevel" % "kind-projector" % versions.kindProjector cross CrossVersion.full)
      )
    ),
    resolvers += Resolver.mavenLocal
  )

lazy val ubjsonDerivation = projectMatrix
  .in(file("ubjson-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons)
  .settings(
    moduleName := "kindlings-ubjson-derivation",
    name := "kindlings-ubjson-derivation",
    description := "UBJson (Universal Binary JSON) ValueCodec derivation using Hearth macros"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)

lazy val yamlDerivation = projectMatrix
  .in(file("yaml-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons)
  .settings(
    moduleName := "kindlings-yaml-derivation",
    name := "kindlings-yaml-derivation",
    description := "Scala-YAML YamlEncoder/YamlDecoder derivation using Hearth macros"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "org.virtuslab" %% "scala-yaml" % versions.scalaYaml
    )
  )

lazy val xmlDerivation = projectMatrix
  .in(file("xml-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons)
  .settings(
    moduleName := "kindlings-xml-derivation",
    name := "kindlings-xml-derivation",
    description := "Scala XML Encoder/Decoder derivation using Hearth macros"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "org.scala-lang.modules" %% "scala-xml" % versions.scalaXml,
      "com.kubuszok" %% "scala-sax-parser" % versions.scalaSaxParser
    ),
    // DeepDispatchSpec derives for 801 subtypes: a few seconds per derivation on an idle machine, more than the default
    // 5 s (a wall-clock deadline) when the build compiles many modules at once.
    Test / scalacOptions += "-Xmacro-settings:xmlDerivation.timeout=60s"
  )

lazy val avroDerivation = projectMatrix
  .in(file("avro-derivation"))
  .someVariations(versions.scalas, List(VirtualAxis.jvm))((useCrossQuotes ++ dev.only1VersionInIDE) *)
  .dependsOn(derivationCommons)
  .settings(
    moduleName := "kindlings-avro-derivation",
    name := "kindlings-avro-derivation",
    description := "Apache Avro AvroSchemaFor/AvroEncoder/AvroDecoder derivation using Hearth macros"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "org.apache.avro" % "avro" % versions.avro
    )
  )

lazy val pureconfigDerivation = projectMatrix
  .in(file("pureconfig-derivation"))
  .someVariations(versions.scalas, List(VirtualAxis.jvm))((useCrossQuotes ++ dev.only1VersionInIDE) *)
  .dependsOn(derivationCommons)
  .settings(
    moduleName := "kindlings-pureconfig-derivation",
    name := "kindlings-pureconfig-derivation",
    description := "PureConfig ConfigReader/ConfigWriter/ConfigConvert derivation using Hearth macros"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "com.github.pureconfig" %% "pureconfig-core" % versions.pureconfig,
      // upstream's failure reasons and exceptions for sealed families (`UnexpectedValueForFieldCoproductHint`,
      // `NoValidCoproductOptionFound`, `CoproductHintException`); no Shapeless/Magnolia, only pureconfig-core
      "com.github.pureconfig" %% "pureconfig-generic-base" % versions.pureconfig
    )
  )

// sconfig pulls in `java.time.Duration` references that need a polyfill on Scala.js /
// Scala Native. Add scala-java-time as a test-time dependency on those platforms so the
// linker can resolve them.
val sconfigJavaTimePolyfill = List(
  MatrixAction
    .ForPlatform(VirtualAxis.js)
    .Configure(
      _.settings(
        libraryDependencies += "io.github.cquiroz" %% "scala-java-time" % versions.scalaJavaTime % Test
      )
    ),
  MatrixAction
    .ForPlatform(VirtualAxis.native)
    .Configure(
      _.settings(
        libraryDependencies += "io.github.cquiroz" %% "scala-java-time" % versions.scalaJavaTime % Test
      )
    )
)

// JVM + Scala 3 only test sources (bytecode-size guards of tuples with more than 22 elements)
val sconfigJvm3TestSources = List(
  MatrixAction
    .ForPlatform(VirtualAxis.jvm)
    .Configure(
      _.settings(
        Test / unmanagedSourceDirectories ++= foldVersion(scalaVersion.value)(
          for3 = Seq(baseDirectory.value / "src" / "test" / "scalajvm-3"),
          for2_13 = Seq.empty
        )
      )
    )
)

lazy val sconfigDerivation = projectMatrix
  .in(file("sconfig-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ sconfigJavaTimePolyfill ++ sconfigJvm3TestSources ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons)
  .settings(
    moduleName := "kindlings-sconfig-derivation",
    name := "kindlings-sconfig-derivation",
    description := "sconfig (HOCON) ConfigReader/ConfigWriter/ConfigCodec derivation using Hearth macros — cross-platform"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "org.ekrich" %% "sconfig" % versions.sconfig
    )
  )

lazy val derivationCommons = projectMatrix
  .in(file("derivation-commons"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .settings(
    moduleName := "kindlings-derivation-commons",
    name := "kindlings-derivation-commons",
    description := "Shared compile-time utilities for Kindlings derivation modules"
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)

// Shared compile-time utilities for the NON-derivation, direct-style macro modules (optics, mock, di).
// Kept separate from `derivation-commons` because those modules are not derivations and must not pull in
// the derivation-specific machinery (DerivationPolicy/DerivationTimeout/...). Currently hosts the opt-in
// generation-logging tracer (GenerationLogging).
lazy val macroCommons = projectMatrix
  .in(file("macro-commons"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .settings(
    moduleName := "kindlings-macro-commons",
    name := "kindlings-macro-commons",
    description := "Shared compile-time utilities for Kindlings direct-style (non-derivation) macro modules"
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)

lazy val jsonSchemaConfigMacroProviders = projectMatrix
  .in(file("json-schema-config-macro-providers"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .settings(
    moduleName := "kindlings-json-schema-config-macro-providers",
    name := "kindlings-json-schema-config-macro-providers",
    description := "Shared macro extension interface for JSON schema configuration discovery"
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)

lazy val tapirSchemaDerivation = projectMatrix
  .in(file("tapir-schema-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons, jsonSchemaConfigMacroProviders)
  .settings(
    moduleName := "kindlings-tapir-schema-derivation",
    name := "kindlings-tapir-schema-derivation",
    description := "Tapir Schema derivation using Hearth macros with JSON-consistent naming"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "com.softwaremill.sttp.tapir" %% "tapir-core" % versions.tapir,
      "io.circe" %% "circe-core" % versions.circe % Test,
      "io.circe" %% "circe-parser" % versions.circe % Test,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-core" % versions.jsoniterScala % Test
    )
  )
  .dependsOn(circeDerivation % Test)
  .dependsOn(jsoniterDerivation % Test)
  .dependsOn(jsoniterJson % Test)
  .settings(
    Test / scalacOptions += "-Xmacro-settings:tapirSchemaDerivation.preferConfig=circe"
  )

lazy val refinedIntegration = projectMatrix
  .in(file("refined-integration"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .settings(
    moduleName := "kindlings-refined-integration",
    name := "kindlings-refined-integration",
    description := "Refined types integration — IsValueType provider for eu.timepit.refined.api.Refined",
    macroExtensionTraits := Seq("hearth.std.StandardMacroExtension")
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(libraryDependencies += "eu.timepit" %% "refined" % versions.refined)

lazy val ironIntegration = projectMatrix
  .in(file("iron-integration"))
  .someVariations(List(versions.scala3), versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .settings(
    moduleName := "kindlings-iron-integration",
    name := "kindlings-iron-integration",
    description := "Iron types integration — IsValueType provider for io.github.iltotore.iron.IronType",
    macroExtensionTraits := Seq("hearth.std.StandardMacroExtension")
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(libraryDependencies += "io.github.iltotore" %% "iron" % versions.iron)

lazy val neotypeIntegration = projectMatrix
  .in(file("neotype-integration"))
  .someVariations(List(versions.scala3), versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .settings(
    moduleName := "kindlings-neotype-integration",
    name := "kindlings-neotype-integration",
    description := "Neotype integration — IsValueType provider for neotype.Newtype and neotype.Subtype",
    macroExtensionTraits := Seq("hearth.std.StandardMacroExtension")
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(libraryDependencies += "io.github.kitlangton" %% "neotype" % versions.neotype)

// scala-newtype-compat (which brings io.estatico:newtype_2.13 onto both Scala 2.13 and Scala 3) is JVM-only.
lazy val newtypeIntegration = projectMatrix
  .in(file("newtype-integration"))
  .someVariations(versions.scalas, List(VirtualAxis.jvm))(
    (useCrossQuotes ++ dev.only1VersionInIDE) *
  )
  .settings(
    moduleName := "kindlings-newtype-integration",
    name := "kindlings-newtype-integration",
    description := "scala-newtype integration — IsValueType provider for @newtype/@newsubtype (via scala-newtype-compat)",
    macroExtensionTraits := Seq("hearth.std.StandardMacroExtension")
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(libraryDependencies += "com.kubuszok" %% "newtype-compat" % versions.newtypeCompat)

lazy val catsDerivation = projectMatrix
  .in(file("cats-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons)
  .settings(
    moduleName := "kindlings-cats-derivation",
    name := "kindlings-cats-derivation",
    description := "Cats type class derivation (Show, Eq, Order, Hash, Semigroup, Monoid, etc.) using Hearth macros"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core" % versions.cats,
      "org.typelevel" %% "alleycats-core" % versions.cats,
      "org.scalacheck" %% "scalacheck" % versions.scalacheck % Test,
      // The discipline law checks kittens runs on its derived instances (`Kittens*LawsSpec`).
      "org.typelevel" %% "cats-laws" % versions.cats % Test,
      "org.typelevel" %% "discipline-munit" % versions.disciplineMunit % Test
    )
  )

lazy val catsTaglessDerivation = projectMatrix
  .in(file("cats-tagless-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons)
  .settings(
    moduleName := "kindlings-cats-tagless-derivation",
    name := "kindlings-cats-tagless-derivation",
    description := "Cats-tagless FunctorK/InvariantK/ContravariantK derivation using Hearth macros"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-tagless-core" % versions.catsTagless
    )
  )

lazy val scalacheckDerivation = projectMatrix
  .in(file("scalacheck-derivation"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(derivationCommons)
  // cats-integration is a TEST dependency only: its `IsCollection`/`IsMap` providers (NonEmptyList, NonEmptyMap, ...)
  // exercise containers that are not Scala `Iterable`s and whose smart constructors can reject input (see issue #218).
  .dependsOn(catsIntegration % Test)
  .settings(
    moduleName := "kindlings-scalacheck-derivation",
    name := "kindlings-scalacheck-derivation",
    description := "ScalaCheck Arbitrary, Cogen, and Shrink derivation using Hearth macros"
  )
  .settings(settings *)
  .settings(hearthMacroAnnotations *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(
    libraryDependencies ++= Seq(
      "org.scalacheck" %% "scalacheck" % versions.scalacheck
    )
  )

lazy val catsIntegration = projectMatrix
  .in(file("cats-integration"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .settings(
    moduleName := "kindlings-cats-integration",
    name := "kindlings-cats-integration",
    description := "Cats data types integration — IsCollection/IsMap providers for NonEmptyList, NonEmptyMap, Chain, etc.",
    macroExtensionTraits := Seq("hearth.std.StandardMacroExtension")
  )
  .settings(settings *)
  .settings(dependencies *)
  .settings(publishSettings *)
  .settings(libraryDependencies += "org.typelevel" %% "cats-core" % versions.cats)

// Iron dependency added conditionally for Scala 3 only (ironIntegration has no Scala 2.13 rows)
// Avro and PureConfig are JVM-only — add as conditional deps for integration tests
val jvmOnlyDerivatonsForIntegrationTests = List(
  MatrixAction.ForPlatform(VirtualAxis.jvm).Configure { project =>
    val suffix = project.id.stripPrefix("integrationTests") // "" or "3"
    project
      .dependsOn(LocalProject(s"avroDerivation$suffix"))
      .dependsOn(LocalProject(s"pureconfigDerivation$suffix"))
      // scala-newtype-compat is JVM-only
      .dependsOn(LocalProject(s"newtypeIntegration$suffix"))
      .settings(
        // Add scalajvm-3 test sources for JVM + Scala 3 only (Iron/Neotype × Avro/PureConfig)
        Test / unmanagedSourceDirectories ++= foldVersion(scalaVersion.value)(
          for3 = Seq(baseDirectory.value / "src" / "test" / "scalajvm-3"),
          for2_13 = Seq.empty
        ),
        libraryDependencies += "com.kubuszok" %% "newtype-compat" % versions.newtypeCompat,
        // @newtype expansion: macro annotations on Scala 2.13, scala-newtype-compat's compiler plugin on Scala 3
        libraryDependencies ++= foldVersion(scalaVersion.value)(
          for3 =
            Seq(compilerPlugin("com.kubuszok" % "newtype-plugin" % versions.newtypeCompat cross CrossVersion.full)),
          for2_13 = Seq.empty
        ),
        scalacOptions ++= foldVersion(scalaVersion.value)(
          for3 = Seq.empty,
          for2_13 = Seq("-Ymacro-annotations")
        )
      )
  }
)

// Iron and neotype dependencies added conditionally for Scala 3 only (ironIntegration and neotypeIntegration have no
// Scala 2.13 rows)
val ironDepForScala3 = List(
  MatrixAction.ForScala(_.isScala3).Configure { project =>
    val suffix = project.id.stripPrefix("integrationTests") // "3", "JS3", "Native3"
    project
      .dependsOn(LocalProject(s"ironIntegration$suffix"))
      .dependsOn(LocalProject(s"neotypeIntegration$suffix"))
  }
)

val ironDepForUpstreamOracleTests = List(
  MatrixAction.ForScala(_.isScala3).Configure { project =>
    val suffix = project.id.stripPrefix("upstreamOracleTests")
    project
      .dependsOn(LocalProject(s"ironIntegration$suffix"))
      .dependsOn(LocalProject(s"neotypeIntegration$suffix"))
  }
)

lazy val integrationTests = projectMatrix
  .in(file("integration-tests"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ ironDepForScala3 ++ jvmOnlyDerivatonsForIntegrationTests ++ nativeEvictionWarn) *
  )
  .dependsOn(
    fastShowPretty,
    circeDerivation,
    jsoniterDerivation,
    ubjsonDerivation,
    yamlDerivation,
    xmlDerivation,
    sconfigDerivation,
    tapirSchemaDerivation,
    parser,
    refinedIntegration,
    catsIntegration,
    catsDerivation,
    scalacheckDerivation
  )
  .settings(noPublishSettings *)
  .settings(settings *)
  .settings(dependencies *)
  .settings(
    libraryDependencies ++= Seq(
      "eu.timepit" %% "refined" % versions.refined,
      "io.circe" %% "circe-core" % versions.circe,
      "io.circe" %% "circe-parser" % versions.circe,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-core" % versions.jsoniterScala,
      "org.virtuslab" %% "scala-yaml" % versions.scalaYaml,
      "com.softwaremill.sttp.tapir" %% "tapir-core" % versions.tapir,
      "org.scala-lang.modules" %% "scala-xml" % versions.scalaXml,
      "com.kubuszok" %% "scala-sax-parser" % versions.scalaSaxParser,
      "org.typelevel" %% "cats-core" % versions.cats,
      "org.ekrich" %% "sconfig" % versions.sconfig
    ),
    libraryDependencies ++= foldVersion(scalaVersion.value)(
      for3 = Seq(
        "io.github.iltotore" %% "iron" % versions.iron,
        "io.github.kitlangton" %% "neotype" % versions.neotype
      ),
      for2_13 = Seq.empty
    )
  )

// Differential ("oracle") tests: the upstream libraries Kindlings mirrors are test-only dependencies here, and the
// suites assert that Kindlings-derived instances behave like upstream's on shared fixtures (tapir's own `Schema.derived`,
// tapir-cats, tapir-iron, iron-circe, iron-jsoniter, ...). Every difference must be listed as an explicit, documented
// exception in the suite. JVM-only: they check behaviour, not platform support, and keep CI cost flat.
lazy val upstreamOracleTests = projectMatrix
  .in(file("upstream-oracle-tests"))
  .someVariations(versions.scalas, List(VirtualAxis.jvm))(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ ironDepForUpstreamOracleTests) *
  )
  .dependsOn(circeDerivation, jsoniterDerivation, tapirSchemaDerivation, catsIntegration, jsoniterJson)
  .dependsOn(avroDerivation)
  .dependsOn(pureconfigDerivation, yamlDerivation, optics)
  .dependsOn(catsDerivation, catsTaglessDerivation, scalacheckDerivation)
  // refined / scala-newtype oracles (tapir-refined, circe-refined, tapir-newtype); scala-newtype-compat is JVM-only, as is
  // this module
  .dependsOn(refinedIntegration, newtypeIntegration)
  .settings(noPublishSettings *)
  .settings(settings *)
  .settings(dependencies *)
  .settings(
    moduleName := "kindlings-upstream-oracle-tests",
    name := "kindlings-upstream-oracle-tests",
    description := "Differential tests comparing Kindlings-derived instances with the upstream libraries they mirror",
    Test / scalacOptions += "-Xmacro-settings:tapirSchemaDerivation.preferConfig=circe",
    // The fixtures of jsoniter-scala's own spec use deprecated collections (`Stream`, `ArrayStack`, `OpenHashMap`, ...)
    // and enumerations with non-public/lazy/mutable values, which jsoniter-scala's macro warns about.
    Test / scalacOptions ++= Seq(
      "-Wconf:msg=(class|object) (Stream|ArrayStack|AnyRefMap|ListMap|OpenHashMap) in package .* is deprecated:s",
      "-Wconf:msg=of Scala enumeration .* using a slower lookup:s"
    ),
    // cats-tagless' Scala 3 `Derive.*` macros are `@experimental`.
    Test / scalacOptions ++= foldVersion(scalaVersion.value)(for3 = Seq("-experimental"), for2_13 = Seq.empty),
    // Upstream macros (tapir's Scala 3 derivation with annotations) fail -Xcheck-macros; Kindlings' own macros are
    // checked with it in their modules' tests.
    scalacOptions --= Seq("-Xcheck-macros"),
    libraryDependencies ++= Seq(
      "io.circe" %% "circe-core" % versions.circe % Test,
      "io.circe" %% "circe-parser" % versions.circe % Test,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-core" % versions.jsoniterScala % Test,
      "com.softwaremill.sttp.tapir" %% "tapir-core" % versions.tapir % Test,
      "com.softwaremill.sttp.tapir" %% "tapir-cats" % versions.tapir % Test,
      "com.softwaremill.sttp.tapir" %% "tapir-apispec-docs" % versions.tapir % Test,
      "org.typelevel" %% "cats-core" % versions.cats % Test,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-macros" % versions.jsoniterScala % Test,
      // circe oracle: circe-generic (semiauto), generic-extras (configured) and jsoniter-scala-circe (circe's Json
      // read/written by jsoniter-scala, the counterpart of kindlings-jsoniter-json)
      "io.circe" %% "circe-generic" % versions.circe % Test,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-circe" % versions.jsoniterScala % Test,
      // optics oracle: SoftwareMill quicklens
      "com.softwaremill.quicklens" %% "quicklens" % versions.quicklens % Test
    ),
    libraryDependencies ++= foldVersion(scalaVersion.value)(
      for3 = Seq("io.circe" %% "circe-generic-extras" % versions.circeGenericExtras3 % Test),
      for2_13 = Seq("io.circe" %% "circe-generic-extras" % versions.circeGenericExtras213 % Test)
    ),
    // avro-derivation's oracle: avro4s v4 on Scala 2.13, v5 on Scala 3 (separate, incompatible major versions)
    libraryDependencies += "com.sksamuel.avro4s" %% "avro4s-core" % (if (scalaBinaryVersion.value == "3")
                                                                       versions.avro4s3
                                                                     else versions.avro4s213) % Test,
    // cats-derivation vs kittens, cats-tagless-derivation vs cats-tagless, scalacheck-derivation vs
    // scalacheck-shapeless (2.13) / scalacheck-derived (3).
    libraryDependencies ++= Seq(
      "org.typelevel" %% "kittens" % versions.kittens % Test,
      "org.typelevel" %% "cats-tagless-core" % versions.catsTagless % Test,
      "org.scalacheck" %% "scalacheck" % versions.scalacheck % Test
    ),
    // cats-tagless' discipline laws for the instances cats-tagless-derivation derives
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-tagless-laws" % versions.catsTagless % Test,
      "org.typelevel" %% "discipline-munit" % versions.catsTaglessDisciplineMunit % Test
    ),
    libraryDependencies ++= foldVersion(scalaVersion.value)(
      for3 = Seq("io.github.martinhh" %% "scalacheck-derived" % versions.scalacheckDerived % Test),
      for2_13 = Seq(
        "org.typelevel" %% "cats-tagless-macros" % versions.catsTagless % Test,
        "com.github.alexarchambault" %% "scalacheck-shapeless_1.18" % versions.scalacheckShapeless % Test
      )
    ),
    libraryDependencies ++= foldVersion(scalaVersion.value)(
      for3 = Seq(
        // pureconfig oracle: pureconfig's hint-aware Scala 3 derivation (`pureconfig.generic.semiauto`)
        "com.github.pureconfig" %% "pureconfig-generic-scala3" % versions.pureconfig % Test,
        "io.github.iltotore" %% "iron" % versions.iron % Test,
        "io.github.iltotore" %% "iron-circe" % versions.iron % Test,
        "io.github.iltotore" %% "iron-jsoniter" % versions.iron % Test,
        "com.softwaremill.sttp.tapir" %% "tapir-iron" % versions.tapir % Test,
        // neotype oracle: neotype-tapir, neotype-circe, neotype-jsoniter
        "io.github.kitlangton" %% "neotype" % versions.neotype % Test,
        "io.github.kitlangton" %% "neotype-tapir" % versions.neotype % Test,
        "io.github.kitlangton" %% "neotype-circe" % versions.neotype % Test,
        "io.github.kitlangton" %% "neotype-jsoniter" % versions.neotype % Test
      ),
      for2_13 = Seq(
        // pureconfig oracle: pureconfig's Shapeless derivation (`pureconfig.generic.semiauto`)
        "com.github.pureconfig" %% "pureconfig-generic" % versions.pureconfig % Test,
        // scala-newtype oracle: tapir-newtype is published for Scala 2.13 only
        "com.softwaremill.sttp.tapir" %% "tapir-newtype" % versions.tapir % Test
      )
    ),
    // refined oracle: tapir-refined, circe-refined
    libraryDependencies ++= Seq(
      "eu.timepit" %% "refined" % versions.refined % Test,
      "com.softwaremill.sttp.tapir" %% "tapir-refined" % versions.tapir % Test,
      "io.circe" %% "circe-refined" % versions.circeRefined % Test,
      "com.kubuszok" %% "newtype-compat" % versions.newtypeCompat % Test
    ),
    //  expansion in the scala-newtype oracle (Scala 2.13 only: tapir-newtype has no Scala 3 artifact)
    Test / scalacOptions ++= foldVersion(scalaVersion.value)(for3 = Seq.empty, for2_13 = Seq("-Ymacro-annotations"))
  )

lazy val derivationPolicyTests = projectMatrix
  .in(file("derivation-policy-tests"))
  .someVariations(versions.scalas, versions.platforms)(
    (useCrossQuotes ++ dev.only1VersionInIDE ++ nativeEvictionWarn) *
  )
  .dependsOn(fastShowPretty, circeDerivation, jsoniterDerivation)
  .settings(noPublishSettings *)
  .settings(settings *)
  .settings(dependencies *)
  .settings(
    moduleName := "kindlings-derivation-policy-tests",
    name := "kindlings-derivation-policy-tests",
    description := "Integration tests for the Kindlings derivation policy (issue #85)",
    // The policy is global per compilation unit, so a single -Xmacro-settings config drives the whole module.
    // Separate entries use ';' (never ',', which the Scala 3 compiler would split inside one option).
    // fastShowPretty: opt-in with an allowed scope + opt-in-by-import (positive cases compile in those scopes).
    // circe / jsoniter: opt-in with NO allowed scope so any derivation in this module is denied (negative cases only,
    // asserted via compileErrors) — proves the gate fires in real codec modules across the encoder/decoder/codec shapes.
    Test / scalacOptions ++= Seq(
      "-Xmacro-settings:fastShowPrettyDerivation.policy.enabled=opt-in",
      "-Xmacro-settings:fastShowPrettyDerivation.policy.allowedScopes=hearth.kindlings.policytest.allowed",
      "-Xmacro-settings:fastShowPrettyDerivation.policy.optInByImport=true",
      "-Xmacro-settings:circeDerivation.policy.enabled=opt-in",
      "-Xmacro-settings:jsoniterDerivation.policy.enabled=opt-in",
      // the opt-in markers (imported, local and private) must not be reported as unused (kubuszok/kindlings#438)
      "-Wunused:imports,locals,privates"
    )
  )

// Code generated by every derivation module, compiled as user code with `-Yexplicit-nulls` (Scala 3 only): a bare `null`
// where a non-nullable type is expected compiles without the flag but not with it (kubuszok/kindlings#440). The fixtures
// derive every module's type classes for the usual shapes; the macros' own code is not compiled with the flag.
lazy val explicitNullsTests = projectMatrix
  .in(file("explicit-nulls-tests"))
  .someVariations(List(versions.scala3), List(VirtualAxis.jvm))(
    (useCrossQuotes ++ dev.only1VersionInIDE) *
  )
  .dependsOn(
    fastShowPretty,
    circeDerivation,
    jsoniterDerivation,
    ubjsonDerivation,
    yamlDerivation,
    xmlDerivation,
    avroDerivation,
    pureconfigDerivation,
    sconfigDerivation,
    tapirSchemaDerivation,
    catsDerivation,
    scalacheckDerivation,
    diffDerivation
  )
  .settings(noPublishSettings *)
  .settings(settings *)
  .settings(dependencies *)
  .settings(
    moduleName := "kindlings-explicit-nulls-tests",
    name := "kindlings-explicit-nulls-tests",
    description := "The code generated by Kindlings' derivations compiled with -Yexplicit-nulls",
    Test / scalacOptions ++= Seq("-Yexplicit-nulls")
  )

// JMH JDK pin: `Jmh/run` forks a runner JVM and JMH forks the benchmark JVMs from the runner's `java.home`, so pointing
// the runner's `javaHome` at a fixed JDK pins every measurement. The maintained choice is Temurin 25 (HotSpot C2):
// GraalVM CE's JIT inlines Kindlings' factory+lambda instances differently (~20% slower on some benchmarks), so
// numbers taken on it are not comparable with what users run. Get it with:
//   export KINDLINGS_BENCH_JAVA_HOME="$(cs java-home --jvm temurin:25)"
// The sbt server reads the variable when it starts: set it before the first `sbt --client` (or `sbt --client shutdown`
// and start again). Without it the benchmarks run on the sbt server's JDK and `Jmh/run` prints a warning.
val benchJavaHomeEnv = "KINDLINGS_BENCH_JAVA_HOME"
val benchJavaHome: Option[File] = sys.env.get(benchJavaHomeEnv).map(_.trim).filter(_.nonEmpty).map(file)
val benchJdkWarning = taskKey[Unit]("Warns when the JMH JDK is not pinned with KINDLINGS_BENCH_JAVA_HOME")

lazy val benchmarks = projectMatrix
  .in(file("benchmarks"))
  .someVariations(versions.scalas, List(VirtualAxis.jvm))(dev.only1VersionInIDE *)
  .enablePlugins(JmhPlugin)
  .dependsOn(
    fastShowPretty,
    circeDerivation,
    jsoniterDerivation,
    catsDerivation,
    catsTaglessDerivation,
    scalacheckDerivation,
    ubjsonDerivation,
    yamlDerivation,
    xmlDerivation,
    avroDerivation,
    pureconfigDerivation,
    sconfigDerivation,
    tapirSchemaDerivation,
    optics,
    tapirOpenapiJsoniter,
    parser
  )
  .settings(noPublishSettings *)
  .settings(settings *)
  .settings(
    moduleName := "kindlings-benchmarks",
    name := "kindlings-benchmarks",
    description := "JMH benchmarks comparing Kindlings derivation against original library derivation",
    scalacOptions --= Seq("-Werror", "-Xfatal-warnings", "-Xcheck-macros"),
    // see `benchJavaHome` above
    Jmh / run / javaHome := benchJavaHome,
    benchJdkWarning := Def.uncached {
      val log = streams.value.log
      benchJavaHome match {
        case Some(home) if !(home / "bin" / "java").exists() =>
          sys.error(s"$benchJavaHomeEnv=$home does not contain bin/java")
        case Some(home) =>
          log.info(s"JMH runs on the pinned JDK $home ($benchJavaHomeEnv)")
        case None =>
          log.warn(
            s"$benchJavaHomeEnv is not set: JMH runs on the sbt server's JDK (${sys.props("java.home")}), so results are " +
              "not comparable with the published ones. Pin Temurin 25: `sbt --client shutdown; " +
              s"""export $benchJavaHomeEnv="$$(cs java-home --jvm temurin:25)"` and run again."""
          )
      }
    },
    Jmh / run := (Jmh / run).dependsOn(benchJdkWarning).evaluated,
    resolvers += Resolver.mavenLocal,
    libraryDependencies ++= Seq(
      "io.circe" %% "circe-parser" % versions.circe,
      "io.circe" %% "circe-generic" % versions.circe,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-macros" % versions.jsoniterScala % Provided,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-circe" % versions.jsoniterScala,
      // optics baseline: SoftwareMill quicklens (which kindlings-optics reimplements)
      "com.softwaremill.quicklens" %% "quicklens" % versions.quicklens,
      // tapir-openapi-jsoniter baseline: sttp-apispec's circe codecs (which the module avoids depending on)
      "com.softwaremill.sttp.apispec" %% "openapi-circe" % versions.sttpApispec,
      "org.typelevel" %% "kittens" % versions.kittens,
      "org.typelevel" %% "cats-tagless-core" % versions.catsTagless,
      // parser baselines
      "com.lihaoyi" %% "fastparse" % versions.fastparse,
      "org.parboiled" %% "parboiled" % versions.parboiled2,
      "org.typelevel" %% "cats-parse" % versions.catsParse,
      "com.github.j-mie6" %% "parsley" % versions.parsley,
      "com.sksamuel.avro4s" %% "avro4s-core" % (if (scalaBinaryVersion.value == "3") versions.avro4s3
                                                else versions.avro4s213)
    ),
    libraryDependencies ++= foldVersion(scalaVersion.value)(
      for2_13 = Seq(
        compilerPlugin("org.typelevel" % "kind-projector" % versions.kindProjector cross CrossVersion.full),
        "com.github.pureconfig" %% "pureconfig-generic" % versions.pureconfig,
        // cats-tagless baseline (`Derive.*` macros; on Scala 3 they are @experimental, so benchmarked on 2.13)
        "org.typelevel" %% "cats-tagless-macros" % versions.catsTagless
      ),
      for3 = Seq(
        "com.github.pureconfig" %% "pureconfig-generic-scala3" % versions.pureconfig
      )
    )
  )
