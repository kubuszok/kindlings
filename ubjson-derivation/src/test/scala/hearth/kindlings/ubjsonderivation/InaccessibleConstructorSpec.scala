package hearth.kindlings.ubjsonderivation

import hearth.MacroSuite
import hearth.kindlings.ubjsonderivation.internal.runtime.UBJsonDerivationUtils

/** A smart constructor guards the invariant: nothing outside the companion may call the constructor. */
final case class UbSmartEmail private (value: String)
object UbSmartEmail {
  def from(s: String): Option[UbSmartEmail] = if (s.contains("@")) Some(new UbSmartEmail(s)) else None
}

/** Derived inside the companion, where the private constructor is accessible. */
final case class UbCompanionEmail private (value: String)
object UbCompanionEmail {
  def apply(s: String): UbCompanionEmail = new UbCompanionEmail(s)
  implicit val codec: UBJsonValueCodec[UbCompanionEmail] = UBJsonValueCodec.derived[UbCompanionEmail]
}

/** Accessible from the whole package (where the specs are). */
final case class UbPackageEmail private[ubjsonderivation] (value: String)

final case class UbUserWithCompanionEmail(name: String, email: UbCompanionEmail)

final class InaccessibleConstructorSpec extends MacroSuite {

  test("a private constructor, derived outside the companion: a clear derivation error") {
    compileErrors(
      """
      hearth.kindlings.ubjsonderivation.UBJsonValueCodec.derived[hearth.kindlings.ubjsonderivation.UbSmartEmail]
      """
    ).check(
      "Cannot construct hearth.kindlings.ubjsonderivation.UbSmartEmail",
      "primary constructor is not accessible here, so a UBJsonValueCodec cannot be derived"
    )
  }

  test("a private constructor, derived inside the companion: the companion's instance is used for a field") {
    val value = UbUserWithCompanionEmail("Ann", UbCompanionEmail("a@b.c"))
    val codec: UBJsonValueCodec[UbUserWithCompanionEmail] = UBJsonValueCodec.derived[UbUserWithCompanionEmail]
    UBJsonDerivationUtils.readFromBytes[UbUserWithCompanionEmail](
      UBJsonDerivationUtils.writeToBytes[UbUserWithCompanionEmail](value)(codec)
    )(codec) ==> value
  }

  test("a private[pkg] constructor, derived inside the package") {
    val value = new UbPackageEmail("a@b.c")
    val codec: UBJsonValueCodec[UbPackageEmail] = UBJsonValueCodec.derived[UbPackageEmail]
    UBJsonDerivationUtils.readFromBytes[UbPackageEmail](
      UBJsonDerivationUtils.writeToBytes[UbPackageEmail](value)(codec)
    )(codec) ==> value
  }
}
