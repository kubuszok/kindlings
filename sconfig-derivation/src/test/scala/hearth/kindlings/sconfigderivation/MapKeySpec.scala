package hearth.kindlings.sconfigderivation

import hearth.MacroSuite
import hearth.kindlings.sconfigderivation.ConfigDecodingError.{CannotConvert, WrongType}
import org.ekrich.config.{ConfigFactory, ConfigRenderOptions, ConfigValue, ConfigValueType}

/** Issue #416: a `Map` whose key is not `String` (a value type, an enum of case objects, any type with a reader) is
  * derived — the key is read with its `ConfigReader` from the key's string value (failures reported under the key),
  * and written with its `ConfigWriter` (which should write a string for the key to round-trip). `String` keys keep
  * the fast path.
  */
final class MapKeySpec extends MacroSuite {

  private def value(hocon: String): ConfigValue = ConfigFactory.parseString(hocon).root

  private def renderConcise(v: ConfigValue): String = v.render(ConfigRenderOptions.concise)

  private def failures(result: Either[ConfigDecodingError, Any]): List[ConfigDecodingError] =
    ConfigDecodingError.flatten(result.left.toOption.getOrElse(fail(s"expected a failure, got $result")))

  group("maps with non-String keys (issue #416)") {

    group("value type (AnyVal) keys") {

      test("reader reads each key as a string value with the key's reader") {
        val r = ConfigReader.derived[WithRoleMap]
        r.from(value("roles { admin = [1, 2], user = [3] }")) ==>
          Right(WithRoleMap(Map(RoleName("admin") -> Vector(1, 2), RoleName("user") -> Vector(3))))
      }

      test("writer writes each key with the key's writer (a string)") {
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
      // Case-object families encoded as plain strings (no discriminator: `withWrappedSubtypes`), so that the
      // key's writer writes a string.
      implicit val cfg: SConfig = SConfig().withWrappedSubtypes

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

      test("codec round-trips") {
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

    group("enum keys written as objects (default discriminator) are rejected on write") {
      test("the key's writer writes an object, which cannot be an object key") {
        val w = ConfigWriter.derived[WithDirectionMap]
        intercept[IllegalArgumentException] {
          w.to(WithDirectionMap(Map(North -> "up")))
        }
      }
    }

    group("keys with a summoned reader") {

      test("a user-provided ConfigReader[Int] reads numeric keys from their string form") {
        implicit val intKeyReader: ConfigReader[Int] = new ConfigReader[Int] {
          def from(v: ConfigValue): Either[ConfigDecodingError, Int] =
            v.valueType match {
              case ConfigValueType.STRING =>
                try Right(v.unwrapped.asInstanceOf[String].toInt)
                catch {
                  case _: NumberFormatException =>
                    Left(ConfigDecodingError.CannotConvert(Nil, s"Cannot convert '${v.unwrapped}' to Int"))
                }
              case other => Left(ConfigDecodingError.WrongType(Nil, "STRING", other.toString))
            }
        }
        val r = ConfigReader.derived[WithIntKeyMap]
        r.from(value("ports { 8080 = http, 80 = web }")) ==> Right(WithIntKeyMap(Map(8080 -> "http", 80 -> "web")))
      }

      test("the writer stringifies what the key's writer writes (a number)") {
        val w = ConfigWriter.derived[WithIntKeyMap]
        renderConcise(w.to(WithIntKeyMap(Map(8080 -> "http")))) ==> """{"ports":{"8080":"http"}}"""
      }
    }
  }
}
