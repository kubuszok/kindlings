package hearth.kindlings.pureconfigderivation

import com.typesafe.config.{ConfigFactory, ConfigRenderOptions, ConfigValue}
import hearth.MacroSuite
import pureconfig.{ConfigCursor, ConfigReader, ConfigWriter}
import pureconfig.error.{CannotConvert, ConfigReaderFailures, ConvertFailure}

/** Issue #416: a `Map[K, V]` whose key is not `String` is derived when `K` has a key codec — a user-provided
  * `KindlingsConfigKeyReader` / `KindlingsConfigKeyWriter`, a built-in one (`String`, `Boolean`, `Char`, the numeric
  * primitives, `BigInt`, `BigDecimal`), or a derived one (a value type, an enum of case objects). Key codecs deal only
  * with the string representation of the key: the key is read from its string with the key reader (failures reported
  * under the key) and written to the object key's string with the key writer. `String` keys keep the fast path unless a
  * user-provided `KindlingsConfigKeyReader[String]` / `KindlingsConfigKeyWriter[String]` is in scope.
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
        "by-direction.sideways" -> CannotConvert(
          "sideways",
          "CardinalDirection",
          "The value is not a valid enum option."
        )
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

  group("key codec built-ins and combinators") {

    def cannotConvert(key: String, toType: String, because: String = ""): ConfigReaderFailures =
      ConfigReaderFailures(ConvertFailure(CannotConvert(key, toType, because), None, ""))

    test("built-in key readers parse the key's string") {
      KindlingsConfigKeyReader[String].fromKey("abc") ==> Right("abc")
      KindlingsConfigKeyReader[Boolean].fromKey("true") ==> Right(true)
      KindlingsConfigKeyReader[Boolean].fromKey("x") ==> Left(cannotConvert("x", "Boolean"))
      KindlingsConfigKeyReader[Char].fromKey("c") ==> Right('c')
      KindlingsConfigKeyReader[Char].fromKey("cc") ==> Left(cannotConvert("cc", "Char"))
      KindlingsConfigKeyReader[Byte].fromKey("1") ==> Right(1.toByte)
      KindlingsConfigKeyReader[Byte].fromKey("x") ==> Left(cannotConvert("x", "Byte"))
      KindlingsConfigKeyReader[Short].fromKey("2") ==> Right(2.toShort)
      KindlingsConfigKeyReader[Short].fromKey("x") ==> Left(cannotConvert("x", "Short"))
      KindlingsConfigKeyReader[Int].fromKey("3") ==> Right(3)
      KindlingsConfigKeyReader[Int].fromKey("x") ==> Left(cannotConvert("x", "Int"))
      KindlingsConfigKeyReader[Long].fromKey("4") ==> Right(4L)
      KindlingsConfigKeyReader[Long].fromKey("x") ==> Left(cannotConvert("x", "Long"))
      KindlingsConfigKeyReader[Float].fromKey("1.5") ==> Right(1.5f)
      KindlingsConfigKeyReader[Float].fromKey("x") ==> Left(cannotConvert("x", "Float"))
      KindlingsConfigKeyReader[Double].fromKey("2.5") ==> Right(2.5)
      KindlingsConfigKeyReader[Double].fromKey("x") ==> Left(cannotConvert("x", "Double"))
      KindlingsConfigKeyReader[BigInt].fromKey("42") ==> Right(BigInt(42))
      KindlingsConfigKeyReader[BigInt].fromKey("x") ==> Left(cannotConvert("x", "BigInt"))
      KindlingsConfigKeyReader[BigDecimal].fromKey("4.2") ==> Right(BigDecimal("4.2"))
      KindlingsConfigKeyReader[BigDecimal].fromKey("x") ==> Left(cannotConvert("x", "BigDecimal"))
    }

    test("built-in key writers stringify the key") {
      KindlingsConfigKeyWriter[String].toKey("abc") ==> "abc"
      KindlingsConfigKeyWriter[Boolean].toKey(true) ==> "true"
      KindlingsConfigKeyWriter[Char].toKey('c') ==> "c"
      KindlingsConfigKeyWriter[Byte].toKey(1.toByte) ==> "1"
      KindlingsConfigKeyWriter[Short].toKey(2.toShort) ==> "2"
      KindlingsConfigKeyWriter[Int].toKey(3) ==> "3"
      KindlingsConfigKeyWriter[Long].toKey(4L) ==> "4"
      KindlingsConfigKeyWriter[Float].toKey(1.5f) ==> "1.5"
      KindlingsConfigKeyWriter[Double].toKey(2.5) ==> "2.5"
      KindlingsConfigKeyWriter[BigInt].toKey(BigInt(42)) ==> "42"
      KindlingsConfigKeyWriter[BigDecimal].toKey(BigDecimal("4.2")) ==> "4.2"
    }

    test("map / emap / contramap") {
      KindlingsConfigKeyReader.forString.map(_.length).fromKey("abc") ==> Right(3)
      KindlingsConfigKeyReader.forInt.emap(i => if (i > 0) Right(i) else Left("must be positive")).fromKey("-1") ==>
        Left(cannotConvert("-1", "validated type", "must be positive"))
      KindlingsConfigKeyReader.forInt
        .emap(i => if (i > 0) Right(i) else Left("must be positive"))
        .fromKey("1") ==> Right(1)
      KindlingsConfigKeyWriter.forInt.contramap((s: String) => s.length).toKey("abcd") ==> "4"
    }

    test("Map[Boolean, String] and Map[BigDecimal, String] round-trip") {
      val r = KindlingsConfigReader.derived[WithBoolKeyMap]
      val w = KindlingsConfigWriter.derived[WithBoolKeyMap]
      val v = WithBoolKeyMap(Map(true -> "yes", false -> "no"))
      r.from(ConfigCursor(w.to(v), Nil)) ==> Right(v)
      val r2 = KindlingsConfigReader.derived[WithBigDecimalKeyMap]
      val w2 = KindlingsConfigWriter.derived[WithBigDecimalKeyMap]
      val v2 = WithBigDecimalKeyMap(Map(BigDecimal("4.2") -> "x"))
      renderConcise(w2.to(v2)) ==> """{"prices":{"4.2":"x"}}"""
      r2.from(cursor("""prices { "4.2" = x }""")) ==> Right(v2)
    }

    test("two maps with the same key type in one derivation round-trip") {
      val r = KindlingsConfigReader.derived[WithTwoWrappedKeyMaps]
      val w = KindlingsConfigWriter.derived[WithTwoWrappedKeyMaps]
      val v = WithTwoWrappedKeyMaps(Map(WrappedString("admin") -> 1), Map(WrappedString("user") -> "x"))
      r.from(ConfigCursor(w.to(v), Nil)) ==> Right(v)
    }

    test("enum keys with an explicitly passed (compile-time evaluable) config") {
      val r = KindlingsConfigReader.derived[WithDirectionMap](using PureConfig())
      val w = KindlingsConfigWriter.derived[WithDirectionMap](using PureConfig())
      val v = WithDirectionMap(Map(North -> "up", South -> "down"))
      r.from(ConfigCursor(w.to(v), Nil)) ==> Right(v)
      renderConcise(w.to(v)) ==> """{"by-direction":{"north":"up","south":"down"}}"""
    }

    test("enum keys with a config known only at runtime (not evaluable at compile time)") {
      def deriveReader(cfg: PureConfig): ConfigReader[WithDirectionMap] =
        KindlingsConfigReader.derived[WithDirectionMap](using cfg)
      def deriveWriter(cfg: PureConfig): ConfigWriter[WithDirectionMap] =
        KindlingsConfigWriter.derived[WithDirectionMap](using cfg)
      val r = deriveReader(PureConfig().withSnakeCaseConstructorNames)
      val w = deriveWriter(PureConfig().withSnakeCaseConstructorNames)
      val v = WithDirectionMap(Map(North -> "up"))
      r.from(ConfigCursor(w.to(v), Nil)) ==> Right(v)
      renderConcise(w.to(v)) ==> """{"by-direction":{"north":"up"}}"""
    }

    test("a key type with no key codec is a compile-time derivation error") {
      compileErrors(
        """
        hearth.kindlings.pureconfigderivation.KindlingsConfigReader.derived[hearth.kindlings.pureconfigderivation.WithCaseClassKeyMap]
        """
      ).check(
        "Map key type",
        "is not String and no key reader could be derived"
      )
      compileErrors(
        """
        hearth.kindlings.pureconfigderivation.KindlingsConfigWriter.derived[hearth.kindlings.pureconfigderivation.WithCaseClassKeyMap]
        """
      ).check(
        "Map key type",
        "is not String and no key writer could be derived"
      )
    }
  }
}
