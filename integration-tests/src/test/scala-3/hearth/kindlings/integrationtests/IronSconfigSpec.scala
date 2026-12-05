package hearth.kindlings.integrationtests

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.numeric.*
import io.github.iltotore.iron.constraint.string.*
import hearth.MacroSuite
import hearth.kindlings.sconfigderivation.{ConfigDecodingError, ConfigReader, ConfigWriter}

final class IronSconfigSpec extends MacroSuite {

  group("Iron + sconfig") {

    test("round-trip") {
      implicit val reader: ConfigReader[IronPerson] = ConfigReader.derived[IronPerson]
      implicit val writer: ConfigWriter[IronPerson] = ConfigWriter.derived[IronPerson]
      val v = IronPerson("Alice", 30)
      val config = writer.to(v)
      val result = reader.from(config)
      assert(result.isRight, s"Expected Right but got $result")
    }

    test("rejects invalid iron value") {
      implicit val reader: ConfigReader[IronPerson] = ConfigReader.derived[IronPerson]
      val config = org.ekrich.config.ConfigFactory.parseString("""name = "Alice"
age = -1""")
      val result = reader.from(config.root)
      assert(result.isLeft, s"Expected Left but got $result")
    }

    test("map keyed by an Iron newtype over String round-trips (issue #416)") {
      val reader: ConfigReader[WithIronKeyMap] = ConfigReader.derived[WithIronKeyMap]
      val writer: ConfigWriter[WithIronKeyMap] = ConfigWriter.derived[WithIronKeyMap]
      val v = WithIronKeyMap(Map(("a": String :| Not[Blank]) -> 1, ("b": String :| Not[Blank]) -> 2))
      reader.from(writer.to(v)) ==> Right(v)
    }

    test("map keyed by an Iron newtype: an invalid key fails under that key (issue #416)") {
      val reader: ConfigReader[WithIronKeyMap] = ConfigReader.derived[WithIronKeyMap]
      val config = org.ekrich.config.ConfigFactory.parseString("""values { " " = 1, a = 2 }""")
      val result = reader.from(config.root)
      val Left(err) = result: @unchecked
      assert(
        ConfigDecodingError.flatten(err).exists(_.path == List("values", " ")),
        s"Expected a failure under the blank key, got $err"
      )
    }

    test("map keyed by an Iron newtype over Int round-trips (issue #416)") {
      val reader: ConfigReader[WithIronIntKeyMap] = ConfigReader.derived[WithIronIntKeyMap]
      val writer: ConfigWriter[WithIronIntKeyMap] = ConfigWriter.derived[WithIronIntKeyMap]
      val v = WithIronIntKeyMap(Map((2: Int :| Positive) -> 1, (3: Int :| Positive) -> 2))
      reader.from(writer.to(v)) ==> Right(v)
    }

    test("map keyed by an Iron newtype over Int: an invalid key fails under that key (issue #416)") {
      val reader: ConfigReader[WithIronIntKeyMap] = ConfigReader.derived[WithIronIntKeyMap]
      val config = org.ekrich.config.ConfigFactory.parseString("""values { "-1" = 1 }""")
      val result = reader.from(config.root)
      val Left(err) = result: @unchecked
      assert(
        ConfigDecodingError.flatten(err).exists(_.path == List("values", "-1")),
        s"Expected a failure under the '-1' key, got $err"
      )
    }
  }
}
