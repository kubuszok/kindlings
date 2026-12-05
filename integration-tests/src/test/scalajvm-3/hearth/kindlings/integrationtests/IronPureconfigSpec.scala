package hearth.kindlings.integrationtests

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.numeric.*
import hearth.MacroSuite
import hearth.kindlings.pureconfigderivation.{KindlingsConfigReader, KindlingsConfigWriter}
import pureconfig.*
import pureconfig.error.ConvertFailure

final class IronPureconfigSpec extends MacroSuite {

  private def cursor(hocon: String): ConfigCursor =
    ConfigCursor(com.typesafe.config.ConfigFactory.parseString(hocon).root(), Nil)

  group("Iron + PureConfig") {

    test("round-trip") {
      val reader: ConfigReader[IronPerson] = KindlingsConfigReader.derived[IronPerson]
      val writer: ConfigWriter[IronPerson] = KindlingsConfigWriter.derived[IronPerson]
      val v = IronPerson("Alice", 30)
      val config = writer.to(v)
      val result = ConfigSource.fromConfig(config.atKey("root")).at("root").load[IronPerson](reader)
      assert(result.isRight, s"Expected Right but got $result")
    }

    test("map keyed by an Iron newtype over Int round-trips (issue #416)") {
      val reader: ConfigReader[WithIronIntKeyMap] = KindlingsConfigReader.derived[WithIronIntKeyMap]
      val writer: ConfigWriter[WithIronIntKeyMap] = KindlingsConfigWriter.derived[WithIronIntKeyMap]
      val v = WithIronIntKeyMap(Map((2: Int :| Positive) -> 1, (3: Int :| Positive) -> 2))
      reader.from(ConfigCursor(writer.to(v), Nil)) ==> Right(v)
    }

    test("map keyed by an Iron newtype over Int: an invalid key fails under that key (issue #416)") {
      val reader: ConfigReader[WithIronIntKeyMap] = KindlingsConfigReader.derived[WithIronIntKeyMap]
      val result = reader.from(cursor("""values { "-1" = 1 }"""))
      val Left(err) = result: @unchecked
      assert(
        err.toList.collect { case ConvertFailure(_, _, path) => path }.contains("values.-1"),
        s"Expected a failure under the '-1' key, got $err"
      )
    }
  }
}
