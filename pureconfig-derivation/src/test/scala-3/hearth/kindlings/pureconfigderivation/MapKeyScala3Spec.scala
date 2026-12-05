package hearth.kindlings.pureconfigderivation

import com.typesafe.config.{ConfigFactory, ConfigRenderOptions, ConfigValue}
import hearth.MacroSuite
import pureconfig.ConfigCursor

// Opaque types are defined in their own object, so that outside of it they are not dealiased.
object PureconfigOpaqueMapKeys {
  opaque type Name = String
  object Name {
    def apply(value: String): Name = value
  }
}

enum PureconfigMapKeyDirection {
  case North, South
}

final case class WithOpaqueKey(byName: Map[PureconfigOpaqueMapKeys.Name, Int])
final case class WithScala3EnumKey(byDirection: Map[PureconfigMapKeyDirection, String])

/** Issue #416 on Scala 3: opaque newtypes and `enum`s as map keys. */
final class MapKeyScala3Spec extends MacroSuite {

  private def cursor(hocon: String): ConfigCursor =
    ConfigCursor(ConfigFactory.parseString(hocon).root(), Nil)

  private def renderConcise(v: ConfigValue): String = v.render(ConfigRenderOptions.concise)

  group("maps with non-String keys (issue #416, Scala 3)") {

    group("opaque newtype over String as key") {

      test("reader reads the key as a string with the key reader") {
        import PureconfigOpaqueMapKeys.*
        val r = KindlingsConfigReader.derived[WithOpaqueKey]
        r.from(cursor("by-name { alice = 1, bob = 2 }")) ==>
          Right(WithOpaqueKey(Map(Name("alice") -> 1, Name("bob") -> 2)))
      }

      test("writer writes the key with the key writer") {
        import PureconfigOpaqueMapKeys.*
        val w = KindlingsConfigWriter.derived[WithOpaqueKey]
        renderConcise(w.to(WithOpaqueKey(Map(Name("alice") -> 1)))) ==> """{"by-name":{"alice":1}}"""
      }

      test("codec round-trips") {
        import PureconfigOpaqueMapKeys.*
        val c = KindlingsConfigConvert.derived[WithOpaqueKey]
        val v = WithOpaqueKey(Map(Name("alice") -> 1, Name("bob") -> 2))
        c.from(ConfigCursor(c.to(v), Nil)) ==> Right(v)
      }
    }

    group("Scala 3 enum as key") {

      test("reader reads the transformed case name") {
        val r = KindlingsConfigReader.derived[WithScala3EnumKey]
        r.from(cursor("by-direction { north = up }")) ==>
          Right(WithScala3EnumKey(Map(PureconfigMapKeyDirection.North -> "up")))
      }

      test("codec round-trips") {
        val c = KindlingsConfigConvert.derived[WithScala3EnumKey]
        val v =
          WithScala3EnumKey(Map(PureconfigMapKeyDirection.North -> "up", PureconfigMapKeyDirection.South -> "down"))
        c.from(ConfigCursor(c.to(v), Nil)) ==> Right(v)
        renderConcise(c.to(v)) ==> """{"by-direction":{"north":"up","south":"down"}}"""
      }

      test("an unknown key name is a failure") {
        val r = KindlingsConfigReader.derived[WithScala3EnumKey]
        assert(r.from(cursor("by-direction { diagonal = x }")).isLeft)
      }
    }
  }
}
