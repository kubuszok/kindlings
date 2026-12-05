package hearth.kindlings.integrationtests

import hearth.MacroSuite
import hearth.kindlings.pureconfigderivation.{KindlingsConfigReader, KindlingsConfigWriter}
import pureconfig.*
import pureconfig.error.ConvertFailure

final class NeotypePureconfigSpec extends MacroSuite {

  private def cursor(hocon: String): ConfigCursor =
    ConfigCursor(com.typesafe.config.ConfigFactory.parseString(hocon).root(), Nil)

  group("Neotype + PureConfig") {

    test("round-trip") {
      val reader: ConfigReader[NeotypePerson] = KindlingsConfigReader.derived[NeotypePerson]
      val writer: ConfigWriter[NeotypePerson] = KindlingsConfigWriter.derived[NeotypePerson]
      val person = NeotypePerson(NeotypeEmail("alice@example.com"), NeotypeAge(30), NeotypeNickname("ally"))
      val config = writer.to(person)
      ConfigSource.fromConfig(config.atKey("root")).at("root").load[NeotypePerson](reader) ==> Right(person)
    }

    test("rejects invalid neotype value") {
      val reader: ConfigReader[NeotypePerson] = KindlingsConfigReader.derived[NeotypePerson]
      val config = ConfigSource.string("""root { email = "not-an-email", age = 30, nickname = "ally" }""")
      val result = config.at("root").load[NeotypePerson](reader)
      assert(result.isLeft, s"Expected Left but got $result")
    }

    test("map keyed by a neotype Newtype[String] round-trips (issue #416)") {
      val reader: ConfigReader[WithNeotypeKeyMap] = KindlingsConfigReader.derived[WithNeotypeKeyMap]
      val writer: ConfigWriter[WithNeotypeKeyMap] = KindlingsConfigWriter.derived[WithNeotypeKeyMap]
      val v = WithNeotypeKeyMap(Map(NeotypeEmail("alice@example.com") -> 1, NeotypeEmail("bob@example.com") -> 2))
      reader.from(ConfigCursor(writer.to(v), Nil)) ==> Right(v)
    }

    test("map keyed by a neotype: an invalid key fails under that key (issue #416)") {
      val reader: ConfigReader[WithNeotypeKeyMap] = KindlingsConfigReader.derived[WithNeotypeKeyMap]
      val result = reader.from(cursor("""values { "not-an-email" = 1 }"""))
      val Left(err) = result: @unchecked
      assert(
        err.toList.collect { case ConvertFailure(_, _, path) => path }.contains("values.not-an-email"),
        s"Expected a failure under the invalid key, got $err"
      )
    }
  }
}
