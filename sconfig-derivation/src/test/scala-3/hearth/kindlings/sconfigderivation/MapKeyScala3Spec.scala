package hearth.kindlings.sconfigderivation

import hearth.MacroSuite
import org.ekrich.config.{ConfigFactory, ConfigRenderOptions, ConfigValue}

// Opaque types are defined in their own object, so that outside of it they are not dealiased.
object SconfigOpaqueMapKeys {
  opaque type Name = String
  object Name {
    def apply(value: String): Name = value
  }
}

enum SconfigMapKeyDirection {
  case North, South
}

final case class WithOpaqueKey(byName: Map[SconfigOpaqueMapKeys.Name, Int])
final case class WithScala3EnumKey(byDirection: Map[SconfigMapKeyDirection, String])

/** Issue #416 on Scala 3: opaque newtypes and `enum`s as map keys. */
final class MapKeyScala3Spec extends MacroSuite {

  private def value(hocon: String): ConfigValue = ConfigFactory.parseString(hocon).root

  private def renderConcise(v: ConfigValue): String = v.render(ConfigRenderOptions.concise)

  group("maps with non-String keys (issue #416, Scala 3)") {

    group("opaque newtype over String as key") {

      test("reader reads the key as a string value") {
        import SconfigOpaqueMapKeys.*
        val r = ConfigReader.derived[WithOpaqueKey]
        r.from(value("by-name { alice = 1, bob = 2 }")) ==>
          Right(WithOpaqueKey(Map(Name("alice") -> 1, Name("bob") -> 2)))
      }

      test("writer writes the unwrapped string") {
        import SconfigOpaqueMapKeys.*
        val w = ConfigWriter.derived[WithOpaqueKey]
        renderConcise(w.to(WithOpaqueKey(Map(Name("alice") -> 1)))) ==> """{"by-name":{"alice":1}}"""
      }

      test("codec round-trips") {
        import SconfigOpaqueMapKeys.*
        val c = ConfigCodec.derived[WithOpaqueKey]
        val v = WithOpaqueKey(Map(Name("alice") -> 1, Name("bob") -> 2))
        c.from(c.to(v)) ==> Right(v)
      }
    }

    group("Scala 3 enum as key (encoded as strings: no discriminator)") {
      implicit val cfg: SConfig = SConfig().withWrappedSubtypes

      test("reader reads the transformed case name") {
        val r = ConfigReader.derived[WithScala3EnumKey]
        r.from(value("by-direction { north = up }")) ==>
          Right(WithScala3EnumKey(Map(SconfigMapKeyDirection.North -> "up")))
      }

      test("codec round-trips") {
        val c = ConfigCodec.derived[WithScala3EnumKey]
        val v = WithScala3EnumKey(Map(SconfigMapKeyDirection.North -> "up", SconfigMapKeyDirection.South -> "down"))
        c.from(c.to(v)) ==> Right(v)
        renderConcise(c.to(v)) ==> """{"by-direction":{"north":"up","south":"down"}}"""
      }

      test("an unknown key name is a failure") {
        val r = ConfigReader.derived[WithScala3EnumKey]
        assert(r.from(value("by-direction { diagonal = x }")).isLeft)
      }
    }
  }
}
