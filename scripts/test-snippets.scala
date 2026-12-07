//> using scala 3.9.0
//> using scala 3.9.0
//> using jvm 26
//> using dep com.kubuszok::scala-cli-md-spec:0.3.0
//> using dep org.tomlj:tomlj:2.2.0

import com.kubuszok.scalaclimdspec.*
import java.io.File
import java.nio.file.{Files, Paths}
import scala.collection.immutable.ListMap
import scala.jdk.CollectionConverters.*
import scala.util.chaining.*

// Kindlings-specific configuration

case class ZensicalConfig(extra: Map[String, String])
object ZensicalConfig {

  /** Reads `[project.extra]` from zensical.toml and flattens it into dotted keys (nested tables) and `[i]` indices
    * (arrays), e.g. `scala.2_13`, `libraries.circe`, so that `{{ scala.2_13 }}`-style macros used in the markdown can
    * be interpolated into snippets.
    */
  def parse(cfgFile: File): Either[String, ZensicalConfig] = {
    import org.tomlj.Toml
    def decode(any: Any): Map[String, String] = any match {
      case table: org.tomlj.TomlTable =>
        table
          .keySet()
          .asScala
          .toList
          .flatMap { k =>
            decode(table.get(k)).map { case (k2, v) => if k2.isEmpty then k -> v else s"$k.$k2" -> v }
          }
          .toMap
      case array: org.tomlj.TomlArray =>
        array
          .toList()
          .asScala
          .toList
          .zipWithIndex
          .flatMap { case (i, idx) =>
            decode(i).map { case (k2, v) => if k2.isEmpty then s"[$idx]" -> v else s"[$idx].$k2" -> v }
          }
          .toMap
      case other => Map("" -> other.toString)
    }
    for {
      parsed <- scala.util.Try(Toml.parse(Paths.get(cfgFile.getAbsolutePath()))).toEither.left.map(_.toString)
      extra <- scala.util.Try(decode(parsed.getTable("project").getTable("extra"))).toEither.left.map(_.toString)
    } yield ZensicalConfig(extra)
  }
}

class KindlingsExtendedRunner(runner: Runner)(
    kindlingsVersion: String,
    zensicalCfg: ZensicalConfig
) extends Runner {

  private val defaultScalaVersion = "2.13.18"
  private val snapshotRepo = "https://central.sonatype.com/repository/maven-snapshots"

  private val replacePatterns = (zensicalCfg.extra + (raw"kindlings_version\(\)" -> kindlingsVersion)).map {
    case (k, v) =>
      (raw"\{\{\s*" + k + raw"\s*\}\}") -> v
  }

  val addDefaultScala: Snippet.Content => Snippet.Content = {
    case Snippet.Content.Single(content) =>
      Snippet.Content.Single(
        if content.contains("//> using scala") then content
        else s"//> using scala $defaultScalaVersion\n$content"
      )
    case Snippet.Content.Multiple(files) =>
      Snippet.Content.Multiple(
        if files.values.exists(_.content.contains("//> using scala")) then files
        else {
          val (fileName, Snippet.Content.Single(content0)) = files.head
          val content1: Snippet.Content.Single =
            Snippet.Content.Single(s"//> using scala $defaultScalaVersion\n$content0")
          ListMap(fileName -> content1) ++ files.tail
        }
      )
  }

  val interpolateTemplates: Snippet.Content => Snippet.Content = {
    case Snippet.Content.Single(content) =>
      Snippet.Content.Single(replacePatterns.foldLeft(content) { case (s, (k, v)) => s.replaceAll(k, v) })
    case Snippet.Content.Multiple(files) =>
      Snippet.Content.Multiple(
        ListMap.from(files.mapValues(interpolateTemplates(_).asInstanceOf[Snippet.Content.Single]))
      )
  }

  val addSnapshotRepo: Snippet.Content => Snippet.Content = {
    case Snippet.Content.Single(content) =>
      Snippet.Content.Single(
        if content.contains("//> using repository") then content
        else content.replaceFirst("(//> using scala [^\n]*\n)", s"$$1//> using repository $snapshotRepo\n")
      )
    case Snippet.Content.Multiple(files) =>
      Snippet.Content.Multiple(
        if files.values.exists(_.content.contains("//> using repository")) then files
        else {
          val (fileName, Snippet.Content.Single(content0)) = files.head
          val content1: Snippet.Content.Single = Snippet.Content.Single(
            content0.replaceFirst("(//> using scala [^\n]*\n)", s"$$1//> using repository $snapshotRepo\n")
          )
          ListMap(fileName -> content1) ++ files.tail
        }
      )
  }

  export runner.{docsDir, filter, tmpDir}

  private val ignored = Map(
    // Dep-only snippets (no actual code, just show how to add the dependency)
    "avro-derivation.md#Installation[2]" -> "Dep-only snippet",
    "cats-derivation.md#Installation[3]" -> "Dep-only snippet",
    "cats-integration.md#Installation[3]" -> "Dep-only snippet",
    "cats-tagless-derivation.md#Installation[3]" -> "Dep-only snippet",
    "di.md#Installation[2]" -> "Dep-only snippet",
    "di-cats.md#Installation[2]" -> "Dep-only snippet",
    "mock.md#Installation[2]" -> "Dep-only snippet",
    "circe-derivation.md#Installation[3]" -> "Dep-only snippet",
    "fast-show-pretty.md#Installation[3]" -> "Dep-only snippet",
    "index.md#Quick start[2]" -> "Dep-only snippet",
    "iron-integration.md#Installation[3]" -> "Dep-only snippet",
    "jsoniter-derivation.md#Installation[3]" -> "Dep-only snippet",
    "neotype-integration.md#Installation[3]" -> "Dep-only snippet",
    "newtype-integration.md#Installation[2]" -> "Dep-only snippet",
    "jsoniter-json.md#Installation[3]" -> "Dep-only snippet",
    "pureconfig-derivation.md#Installation[2]" -> "Dep-only snippet",
    "refined-integration.md#Installation[3]" -> "Dep-only snippet",
    "scalacheck-derivation.md#Installation[3]" -> "Dep-only snippet",
    "sconfig-derivation.md#Installation[3]" -> "Dep-only snippet",
    "tapir-schema-derivation.md#Installation[4]" -> "Dep-only snippet",
    "tapir-openapi-jsoniter.md#Installation[2]" -> "Dep-only snippet",
    "ubjson-derivation.md#Installation[3]" -> "Dep-only snippet",
    "xml-derivation.md#Installation[4]" -> "Dep-only snippet",
    "yaml-derivation.md#Installation[3]" -> "Dep-only snippet",
    // Runtime issues in script mode (compilation succeeds)
    "scalacheck-derivation.md#Usage examples[4]" -> "Recursive Arbitrary may stack overflow in script mode",
    "tapir-schema-derivation.md#Usage examples[5]" -> "Initialization order issue with implicit val in script wrapper"
  )

  extension (snippet: Snippet)
    def adjusted: Snippet =
      // interpolate templates before Default adjustments
      runner.adjusted(snippet.copy(content = interpolateTemplates(snippet.content)))

    def howToRun: Runner.Strategy =
      ignored.get(snippet.stableName).fold(runner.howToRun(snippet))(Runner.Strategy.Ignore(_))

  extension (snippets: List[Snippet])
    def adjusted: List[Snippet] = runner.adjusted(snippets).map { snippet =>
      // add default Scala but only to those snippets that are already run (adding it before would make all of them run)
      howToRun(snippet) match
        case Runner.Strategy.Ignore(_) => snippet
        case _                         => snippet.copy(content = addSnapshotRepo(addDefaultScala(snippet.content)))
    }
}

/** Usage:
  *
  * From the project root (if called from other directory, adapt path after PWD accordingly):
  *
  * on CI:
  * {{{
  * # run all tests, use artifacts published locally from current tag
  * scala-cli run scripts/test-snippets.scala -- --extra "kindlings-version=$(sbt -batch -error 'print fastShowPretty/version')" "$PWD/docs/user-guide"
  * }}}
  *
  * during development:
  * {{{
  * # sbt publish-local-for-tests
  * # fix the version to what sbt generated, fix tmp directory to something to be able to preview generated files
  * scala-cli run scripts/test-snippets.scala -- --extra "kindlings-version=0.1.x-n-g1234567-SNAPSHOT" --test-only "circe-derivation.md*" "$PWD/docs/user-guide" "/tmp/docs-snippets"
  * }}}
  */
@main def testKindlingsSnippets(args: String*): Unit = testSnippets(args.toArray) { cfg =>
  KindlingsExtendedRunner(Runner.Default(cfg))(
    kindlingsVersion = cfg
      .extra("kindlings-version")
      .trim
      .pipe("\\[([0-9]+)m".r.replaceAllIn(_, "")) // remove possible console coloring from sbt
      .pipe(raw"(?U)\s".r.replaceAllIn(_, "")) // remove possible ESC characters
      .replaceAll("\\[0J", ""), // replace this one offending thing
    zensicalCfg = ZensicalConfig
      .parse(File(s"${cfg.docsDir}/../zensical.toml").getAbsoluteFile())
      .fold(s => throw Exception(s), identity)
  )
}
