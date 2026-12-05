package hearth.kindlings.sconfigderivation

import hearth.MacroSuite
import hearth.kindlings.sconfigderivation.ConfigDecodingError.{CannotConvert, WrongType}
import org.ekrich.config.{ConfigFactory, ConfigRenderOptions, ConfigValue}

/** Issue #416: a `Map[K, V]` whose key is not `String` is derived when `K` has a key codec — a user-provided
  * `ConfigKeyReader` / `ConfigKeyWriter`, a built-in one (`String`, `Boolean`, `Char`, the numeric primitives,
  * `BigInt`, `BigDecimal`), or a derived one (a value type, an enum of case objects). Key codecs deal only with the
  * string representation of the key: the key is read from its string with the key reader (failures reported under the
  * key) and written to the object key's string with the key writer. `String` keys keep the fast path unless a
  * user-provided `ConfigKeyReader[String]` / `ConfigKeyWriter[String]` is in scope.
  */
final class MapKeySpec extends MacroSuite {

  private def value(hocon: String): ConfigValue = ConfigFactory.parseString(hocon).root

  private def renderConcise(v: ConfigValue): String = v.render(ConfigRenderOptions.concise)

  private def failures(result: Either[ConfigDecodingError, Any]): List[ConfigDecodingError] =
    ConfigDecodingError.flatten(result.left.toOption.getOrElse(fail(s"expected a failure, got $result")))

  group("maps with non-String keys (issue #416)") {

    group("value type (AnyVal) keys") {

      test("reader reads each key as a string with the key reader") {
        val r = ConfigReader.derived[WithRoleMap]
        r.from(value("roles { admin = [1, 2], user = [3] }")) ==>
          Right(WithRoleMap(Map(RoleName("admin") -> Vector(1, 2), RoleName("user") -> Vector(3))))
      }

      test("writer writes each key with the key writer") {
        val w = ConfigWriter.derived[WithRoleMap]
        renderConcise(w.to(WithRoleMap(Map(RoleName("admin") -> Vector(1, 2))))) ==> """{"roles":{"admin":[1,2]}}"""
      }

      test("codec round-trips") {
        val c = ConfigCodec.derived[WithRoleMap]
        val v = WithRoleMap(Map(RoleName("admin") -> Vector(1, 2), RoleName("user") -> Vector(3)))
        c.from(c.to(v)) ==> Right(v)
      }

      test("a failing value is reported under its key") {
        val r = ConfigReader.derived[WithRoleMap]
        failures(r.from(value("roles { admin = [x], user = [1] }"))) ==> List(
          WrongType(List("roles", "admin", "0"), "NUMBER", "STRING")
        )
      }
    }

    group("enum (case object family) keys") {

      test("reader reads each key by the transformed case name") {
        val r = ConfigReader.derived[WithDirectionMap]
        r.from(value("by-direction { north = up, south = down }")) ==>
          Right(WithDirectionMap(Map(North -> "up", South -> "down")))
      }

      test("writer writes each case object as its transformed name") {
        val w = ConfigWriter.derived[WithDirectionMap]
        renderConcise(w.to(WithDirectionMap(Map(North -> "up")))) ==>
          """{"by-direction":{"north":"up"}}"""
      }

      test("codec round-trips (independently of the discriminator: keys are strings)") {
        val c = ConfigCodec.derived[WithDirectionMap]
        val v = WithDirectionMap(Map(North -> "up", West -> "left"))
        c.from(c.to(v)) ==> Right(v)
      }

      test("an unknown key name fails under that key") {
        val r = ConfigReader.derived[WithDirectionMap]
        failures(r.from(value("by-direction { diagonal = x }"))) ==> List(
          CannotConvert(
            List("by-direction", "diagonal"),
            "Cannot convert 'diagonal' to CardinalDirection: The value is not a valid enum option."
          )
        )
      }
    }

    group("built-in scalar keys") {

      test("Map[Int, String] reads numeric keys from their string form") {
        val r = ConfigReader.derived[WithIntKeyMap]
        r.from(value("ports { 8080 = http, 80 = web }")) ==> Right(WithIntKeyMap(Map(8080 -> "http", 80 -> "web")))
      }

      test("Map[Int, String] writes numeric keys as their string form") {
        val w = ConfigWriter.derived[WithIntKeyMap]
        renderConcise(w.to(WithIntKeyMap(Map(8080 -> "http")))) ==> """{"ports":{"8080":"http"}}"""
      }

      test("a non-numeric Int key fails under that key") {
        val r = ConfigReader.derived[WithIntKeyMap]
        failures(r.from(value("ports { x = http }"))) ==> List(
          CannotConvert(List("ports", "x"), "Cannot convert 'x' to Int")
        )
      }
    }

    group("user-provided key codecs") {

      test("a user ConfigKeyReader/ConfigKeyWriter takes precedence (even for String keys)") {
        implicit val reversingKeyReader: ConfigKeyReader[String] =
          ConfigKeyReader.instance(s => Right(s.reverse))
        implicit val reversingKeyWriter: ConfigKeyWriter[String] =
          ConfigKeyWriter.instance(_.reverse)
        val c = ConfigCodec.derived[WithMap]
        val v = WithMap(Map("ab" -> 1))
        renderConcise(c.to(v)) ==> """{"scores":{"ba":1}}"""
        c.from(value("{ scores { ba = 1 } }")) ==> Right(v)
      }
    }
  }
}
