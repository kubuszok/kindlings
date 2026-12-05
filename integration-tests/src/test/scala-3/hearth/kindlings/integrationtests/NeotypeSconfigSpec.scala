package hearth.kindlings.integrationtests

import hearth.MacroSuite
import hearth.kindlings.sconfigderivation.{ConfigDecodingError, ConfigReader, ConfigWriter}

final class NeotypeSconfigSpec extends MacroSuite {

  group("Neotype + sconfig") {

    test("round-trip") {
      val reader: ConfigReader[NeotypePerson] = ConfigReader.derived[NeotypePerson]
      val writer: ConfigWriter[NeotypePerson] = ConfigWriter.derived[NeotypePerson]
      val person = NeotypePerson(NeotypeEmail("alice@example.com"), NeotypeAge(30), NeotypeNickname("ally"))
      reader.from(writer.to(person)) ==> Right(person)
    }

    test("rejects invalid neotype value") {
      val reader: ConfigReader[NeotypePerson] = ConfigReader.derived[NeotypePerson]
      val config = org.ekrich.config.ConfigFactory.parseString("""email = "alice@example.com"
age = -1
nickname = "ally"""")
      val result = reader.from(config.root)
      assert(result.isLeft, s"Expected Left but got $result")
    }

    test("map keyed by a neotype Newtype[String] round-trips (issue #416)") {
      val reader: ConfigReader[WithNeotypeKeyMap] = ConfigReader.derived[WithNeotypeKeyMap]
      val writer: ConfigWriter[WithNeotypeKeyMap] = ConfigWriter.derived[WithNeotypeKeyMap]
      val v = WithNeotypeKeyMap(Map(NeotypeEmail("alice@example.com") -> 1, NeotypeEmail("bob@example.com") -> 2))
      reader.from(writer.to(v)) ==> Right(v)
    }

    test("map keyed by a neotype: an invalid key fails under that key (issue #416)") {
      val reader: ConfigReader[WithNeotypeKeyMap] = ConfigReader.derived[WithNeotypeKeyMap]
      val config = org.ekrich.config.ConfigFactory.parseString("""values { "not-an-email" = 1 }""")
      val result = reader.from(config.root)
      val Left(err) = result: @unchecked
      assert(
        ConfigDecodingError.flatten(err).exists(_.path == List("values", "not-an-email")),
        s"Expected a failure under the invalid key, got $err"
      )
    }
  }
}
