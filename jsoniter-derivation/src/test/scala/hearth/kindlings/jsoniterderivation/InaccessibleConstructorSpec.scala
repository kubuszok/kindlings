package hearth.kindlings.jsoniterderivation

import hearth.MacroSuite
import com.github.plokhotnyuk.jsoniter_scala.core.{readFromString, writeToString, JsonValueCodec}

/** A smart constructor guards the invariant: nothing outside the companion may call the constructor. */
final case class JsoniterSmartEmail private (value: String)
object JsoniterSmartEmail {
  def from(s: String): Option[JsoniterSmartEmail] = if (s.contains("@")) Some(new JsoniterSmartEmail(s)) else None
}

/** Derived inside the companion, where the private constructor is accessible. */
final case class JsoniterCompanionEmail private (value: String)
object JsoniterCompanionEmail {
  def apply(s: String): JsoniterCompanionEmail = new JsoniterCompanionEmail(s)
  implicit val codec: JsonValueCodec[JsoniterCompanionEmail] = KindlingsJsonValueCodec.derived[JsoniterCompanionEmail]
}

/** Accessible from the whole package (where the specs are). */
final case class JsoniterPackageEmail private[jsoniterderivation] (value: String)

final case class JsoniterUserWithCompanionEmail(name: String, email: JsoniterCompanionEmail)

final class InaccessibleConstructorSpec extends MacroSuite {

  test("a private constructor, derived outside the companion: a clear derivation error") {
    compileErrors(
      """
      hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[hearth.kindlings.jsoniterderivation.JsoniterSmartEmail]
      """
    ).check(
      "Cannot construct hearth.kindlings.jsoniterderivation.JsoniterSmartEmail",
      "primary constructor is not accessible here, so a JsonValueCodec cannot be derived"
    )
  }

  test("a private constructor, derived inside the companion: the companion's instance is used for a field") {
    val value = JsoniterUserWithCompanionEmail("Ann", JsoniterCompanionEmail("a@b.c"))
    val codec: JsonValueCodec[JsoniterUserWithCompanionEmail] =
      KindlingsJsonValueCodec.derived[JsoniterUserWithCompanionEmail]
    readFromString[JsoniterUserWithCompanionEmail](writeToString(value)(codec))(codec) ==> value
  }

  test("a private[pkg] constructor, derived inside the package") {
    val value = new JsoniterPackageEmail("a@b.c")
    val codec: JsonValueCodec[JsoniterPackageEmail] = KindlingsJsonValueCodec.derived[JsoniterPackageEmail]
    readFromString[JsoniterPackageEmail](writeToString(value)(codec))(codec) ==> value
  }
}
