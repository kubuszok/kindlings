package hearth.kindlings.avroderivation

import hearth.MacroSuite

/** A smart constructor guards the invariant: nothing outside the companion may call the constructor. */
final case class AvroSmartEmail private (value: String)
object AvroSmartEmail {
  def from(s: String): Option[AvroSmartEmail] = if (s.contains("@")) Some(new AvroSmartEmail(s)) else None
}

/** Derived inside the companion, where the private constructor is accessible. */
final case class AvroCompanionEmail private (value: String)
object AvroCompanionEmail {
  def apply(s: String): AvroCompanionEmail = new AvroCompanionEmail(s)
  implicit val decoder: AvroDecoder[AvroCompanionEmail] = AvroDecoder.derived[AvroCompanionEmail]
}

/** Accessible from the whole package (where the specs are). */
final case class AvroPackageEmail private[avroderivation] (value: String)

final case class AvroUserWithCompanionEmail(name: String, email: AvroCompanionEmail)

final class InaccessibleConstructorSpec extends MacroSuite {

  test("a private constructor, derived outside the companion: a clear derivation error") {
    compileErrors(
      """
      hearth.kindlings.avroderivation.AvroDecoder.derived[hearth.kindlings.avroderivation.AvroSmartEmail]
      """
    ).check(
      "Cannot construct hearth.kindlings.avroderivation.AvroSmartEmail",
      "primary constructor is not accessible here, so an AvroDecoder cannot be derived"
    )
  }

  test("a private constructor, derived inside the companion: the companion's instance is used for a field") {
    val value = AvroUserWithCompanionEmail("Ann", AvroCompanionEmail("a@b.c"))
    AvroDecoder.decode[AvroUserWithCompanionEmail](AvroEncoder.encode(value)) ==> value
  }

  test("a private[pkg] constructor, derived inside the package") {
    val value = new AvroPackageEmail("a@b.c")
    AvroDecoder.decode[AvroPackageEmail](AvroEncoder.encode(value)) ==> value
  }
}
