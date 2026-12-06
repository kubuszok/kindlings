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

  group("key codec built-ins and combinators") {

    test("built-in key readers parse the key's string") {
      ConfigKeyReader[String].fromKey("abc") ==> Right("abc")
      ConfigKeyReader[Boolean].fromKey("true") ==> Right(true)
      ConfigKeyReader[Boolean].fromKey("x") ==> Left(CannotConvert(Nil, "Cannot convert 'x' to Boolean"))
      ConfigKeyReader[Char].fromKey("c") ==> Right('c')
      ConfigKeyReader[Char].fromKey("cc") ==> Left(CannotConvert(Nil, "Cannot convert 'cc' to Char"))
      ConfigKeyReader[Byte].fromKey("1") ==> Right(1.toByte)
      ConfigKeyReader[Byte].fromKey("x") ==> Left(CannotConvert(Nil, "Cannot convert 'x' to Byte"))
      ConfigKeyReader[Short].fromKey("2") ==> Right(2.toShort)
      ConfigKeyReader[Short].fromKey("x") ==> Left(CannotConvert(Nil, "Cannot convert 'x' to Short"))
      ConfigKeyReader[Int].fromKey("3") ==> Right(3)
      ConfigKeyReader[Int].fromKey("x") ==> Left(CannotConvert(Nil, "Cannot convert 'x' to Int"))
      ConfigKeyReader[Long].fromKey("4") ==> Right(4L)
      ConfigKeyReader[Long].fromKey("x") ==> Left(CannotConvert(Nil, "Cannot convert 'x' to Long"))
      ConfigKeyReader[Float].fromKey("1.5") ==> Right(1.5f)
      ConfigKeyReader[Float].fromKey("x") ==> Left(CannotConvert(Nil, "Cannot convert 'x' to Float"))
      ConfigKeyReader[Double].fromKey("2.5") ==> Right(2.5)
      ConfigKeyReader[Double].fromKey("x") ==> Left(CannotConvert(Nil, "Cannot convert 'x' to Double"))
      ConfigKeyReader[BigInt].fromKey("42") ==> Right(BigInt(42))
      ConfigKeyReader[BigInt].fromKey("x") ==> Left(CannotConvert(Nil, "Cannot convert 'x' to BigInt"))
      ConfigKeyReader[BigDecimal].fromKey("4.2") ==> Right(BigDecimal("4.2"))
      ConfigKeyReader[BigDecimal].fromKey("x") ==> Left(CannotConvert(Nil, "Cannot convert 'x' to BigDecimal"))
    }

    test("built-in key writers stringify the key") {
      ConfigKeyWriter[String].toKey("abc") ==> "abc"
      ConfigKeyWriter[Boolean].toKey(true) ==> "true"
      ConfigKeyWriter[Char].toKey('c') ==> "c"
      ConfigKeyWriter[Byte].toKey(1.toByte) ==> "1"
      ConfigKeyWriter[Short].toKey(2.toShort) ==> "2"
      ConfigKeyWriter[Int].toKey(3) ==> "3"
      ConfigKeyWriter[Long].toKey(4L) ==> "4"
      ConfigKeyWriter[Float].toKey(1.5f) ==> "1.5"
      ConfigKeyWriter[Double].toKey(2.5) ==> "2.5"
      ConfigKeyWriter[BigInt].toKey(BigInt(42)) ==> "42"
      ConfigKeyWriter[BigDecimal].toKey(BigDecimal("4.2")) ==> "4.2"
    }

    test("map / emap / contramap") {
      ConfigKeyReader.forString.map(_.length).fromKey("abc") ==> Right(3)
      ConfigKeyReader.forInt.emap(i => if (i > 0) Right(i) else Left("must be positive")).fromKey("-1") ==>
        Left(CannotConvert(Nil, "must be positive"))
      ConfigKeyReader.forInt.emap(i => if (i > 0) Right(i) else Left("must be positive")).fromKey("1") ==> Right(1)
      ConfigKeyWriter.forInt.contramap((s: String) => s.length).toKey("abcd") ==> "4"
    }

    test("Map[Boolean, String] and Map[BigDecimal, String] round-trip") {
      val c = ConfigCodec.derived[WithBoolKeyMap]
      val v = WithBoolKeyMap(Map(true -> "yes", false -> "no"))
      c.from(c.to(v)) ==> Right(v)
      val c2 = ConfigCodec.derived[WithBigDecimalKeyMap]
      val v2 = WithBigDecimalKeyMap(Map(BigDecimal("4.2") -> "x"))
      renderConcise(c2.to(v2)) ==> """{"prices":{"4.2":"x"}}"""
      c2.from(value("""prices { "4.2" = x }""")) ==> Right(v2)
    }

    test("two maps with the same key type in one derivation round-trip") {
      val c = ConfigCodec.derived[WithTwoRoleMaps]
      val v = WithTwoRoleMaps(Map(RoleName("admin") -> 1), Map(RoleName("user") -> "x"))
      c.from(c.to(v)) ==> Right(v)
    }

    test("enum keys with an explicitly passed (compile-time evaluable) config") {
      val r = ConfigReader.derived[WithDirectionMap](using SConfig())
      val w = ConfigWriter.derived[WithDirectionMap](using SConfig())
      val v = WithDirectionMap(Map(North -> "up", South -> "down"))
      r.from(w.to(v)) ==> Right(v)
      renderConcise(w.to(v)) ==> """{"by-direction":{"north":"up","south":"down"}}"""
    }

    test("enum keys with a config known only at runtime (not evaluable at compile time)") {
      def deriveReader(cfg: SConfig): ConfigReader[WithDirectionMap] = ConfigReader.derived[WithDirectionMap](using cfg)
      def deriveWriter(cfg: SConfig): ConfigWriter[WithDirectionMap] = ConfigWriter.derived[WithDirectionMap](using cfg)
      val r = deriveReader(SConfig().withSnakeCaseConstructorNames)
      val w = deriveWriter(SConfig().withSnakeCaseConstructorNames)
      val v = WithDirectionMap(Map(North -> "up"))
      r.from(w.to(v)) ==> Right(v)
      renderConcise(w.to(v)) ==> """{"by-direction":{"north":"up"}}"""
    }

    test("a key type with no key codec is a compile-time derivation error") {
      compileErrors(
        """
        hearth.kindlings.sconfigderivation.ConfigReader.derived[hearth.kindlings.sconfigderivation.WithCaseClassKeyMap]
        """
      ).check(
        "Map key type",
        "is not String and no key reader could be derived"
      )
      compileErrors(
        """
        hearth.kindlings.sconfigderivation.ConfigWriter.derived[hearth.kindlings.sconfigderivation.WithCaseClassKeyMap]
        """
      ).check(
        "Map key type",
        "is not String and no key writer could be derived"
      )
    }
  }
}
