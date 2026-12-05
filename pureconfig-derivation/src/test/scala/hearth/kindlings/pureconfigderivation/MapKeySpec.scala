package hearth.kindlings.pureconfigderivation

import com.typesafe.config.{ConfigFactory, ConfigRenderOptions, ConfigValue}
import hearth.MacroSuite
import pureconfig.ConfigCursor
import pureconfig.error.{CannotConvert, ConfigReaderFailures, ConvertFailure}

/** Issue #416: a `Map[K, V]` whose key is not `String` is derived when `K` has a key codec — a user-provided
  * `KindlingsConfigKeyReader` / `KindlingsConfigKeyWriter`, a built-in one (`String`, `Boolean`, `Char`, the numeric
  * primitives, `BigInt`, `BigDecimal`), or a derived one (a value type, an enum of case objects). Key codecs deal only
  * with the string representation of the key: the key is read from its string with the key reader (failures reported
  * under the key) and written to the object key's string with the key writer. `String` keys keep the fast path unless
  * a user-provided `KindlingsConfigKeyReader[String]` / `KindlingsConfigKeyWriter[String]` is in scope.
  */
final class MapKeySpec extends MacroSuite {

  private def cursor(hocon: String): ConfigCursor =
    ConfigCursor(ConfigFactory.parseString(hocon).root(), Nil)

  private def renderConcise(value: ConfigValue): String =
    value.render(ConfigRenderOptions.concise())

  private def reasons(result: Either[ConfigReaderFailures, Any]): List[(String, Any)] =
    result.left.toOption.get.toList.map { case ConvertFailure(reason, _, path) => (path, reason); case f => ("?", f) }

  group("value type (AnyVal) keys") {

    test("reader reads each key as a string with the key reader") {
      val r = KindlingsConfigReader.derived[WithWrappedStringKeyMap]
      r.from(cursor("roles { admin = [1, 2], user = [3] }")) ==>
        Right(WithWrappedStringKeyMap(Map(WrappedString("admin") -> Vector(1, 2), WrappedString("user") -> Vector(3))))
    }

    test("writer writes each key with the key writer") {
      val w = KindlingsConfigWriter.derived[WithWrappedStringKeyMap]
      renderConcise(w.to(WithWrappedStringKeyMap(Map(WrappedString("admin") -> Vector(1, 2))))) ==>
        """{"roles":{"admin":[1,2]}}"""
    }

    test("codec round-trips") {
      val c = KindlingsConfigConvert.derived[WithWrappedStringKeyMap]
      val v = WithWrappedStringKeyMap(Map(WrappedString("admin") -> Vector(1, 2), WrappedString("user") -> Vector(3)))
      c.from(ConfigCursor(c.to(v), Nil)) ==> Right(v)
    }
  }

  group("enum (case object family) keys") {

    test("reader reads each key by the transformed case name") {
      val r = KindlingsConfigReader.derived[WithDirectionMap]
      r.from(cursor("by-direction { north = up, west = left }")) ==>
        Right(WithDirectionMap(Map(North -> "up", West -> "left")))
    }

    test("writer writes each key by the transformed case name") {
      val w = KindlingsConfigWriter.derived[WithDirectionMap]
      renderConcise(w.to(WithDirectionMap(Map(North -> "up")))) ==> """{"by-direction":{"north":"up"}}"""
    }

    test("codec round-trips (independently of the discriminator: keys are strings)") {
      val c = KindlingsConfigConvert.derived[WithDirectionMap]
      val v = WithDirectionMap(Map(North -> "up", West -> "left"))
      c.from(ConfigCursor(c.to(v), Nil)) ==> Right(v)
    }

    test("an unknown key name fails under that key") {
      val r = KindlingsConfigReader.derived[WithDirectionMap]
      reasons(r.from(cursor("by-direction { sideways = x }"))) ==> List(
        "by-direction.sideways" -> CannotConvert("sideways", "CardinalDirection", "The value is not a valid enum option.")
      )
    }
  }

  group("built-in scalar keys") {

    test("Map[Int, String] reads numeric keys from their string form") {
      val r = KindlingsConfigReader.derived[WithIntKeyMap]
      r.from(cursor("ports { 8080 = http, 80 = web }")) ==> Right(WithIntKeyMap(Map(8080 -> "http", 80 -> "web")))
    }

    test("Map[Int, String] writes numeric keys as their string form") {
      val w = KindlingsConfigWriter.derived[WithIntKeyMap]
      renderConcise(w.to(WithIntKeyMap(Map(8080 -> "http")))) ==> """{"ports":{"8080":"http"}}"""
    }

    test("a non-numeric Int key fails under that key") {
      val r = KindlingsConfigReader.derived[WithIntKeyMap]
      reasons(r.from(cursor("ports { x = http }"))) ==> List(
        "ports.x" -> CannotConvert("x", "Int", "")
      )
    }
  }

  group("user-provided key codecs") {

    // Note: `Map[String, V]` itself is read/written by upstream pureconfig's own `mapReader` / `mapWriter`
    // (found by the use-implicit rule before our map rule runs), so a user key codec matters for non-`String` keys.
    test("a user KindlingsConfigKeyReader/KindlingsConfigKeyWriter takes precedence over the derived one") {
      implicit val reversingKeyReader: KindlingsConfigKeyReader[WrappedString] =
        KindlingsConfigKeyReader.instance(s => Right(WrappedString(s.reverse)))
      implicit val reversingKeyWriter: KindlingsConfigKeyWriter[WrappedString] =
        KindlingsConfigKeyWriter.instance(_.value.reverse)
      val r = KindlingsConfigReader.derived[WithWrappedStringKeyMap]
      val w = KindlingsConfigWriter.derived[WithWrappedStringKeyMap]
      val v = WithWrappedStringKeyMap(Map(WrappedString("ab") -> Vector(1)))
      renderConcise(w.to(v)) ==> """{"roles":{"ba":[1]}}"""
      r.from(cursor("roles { ba = [1] }")) ==> Right(v)
    }
  }
}
