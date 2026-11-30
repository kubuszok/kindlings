package hearth.kindlings.sconfigderivation

import hearth.MacroSuite

/** A smart constructor guards the invariant: nothing outside the companion may call the constructor. */
final case class ScSmartEmail private (value: String)
object ScSmartEmail {
  def from(s: String): Option[ScSmartEmail] = if (s.contains("@")) Some(new ScSmartEmail(s)) else None
}

/** Derived inside the companion, where the private constructor is accessible. */
final case class ScCompanionEmail private (value: String)
object ScCompanionEmail {
  def apply(s: String): ScCompanionEmail = new ScCompanionEmail(s)
  implicit val reader: ConfigReader[ScCompanionEmail] = ConfigReader.derived[ScCompanionEmail]
}

/** Accessible from the whole package (where the specs are). */
final case class ScPackageEmail private[sconfigderivation] (value: String)

final case class ScUserWithCompanionEmail(name: String, email: ScCompanionEmail)

final class InaccessibleConstructorSpec extends MacroSuite {

  test("a private constructor, derived outside the companion: a clear derivation error") {
    compileErrors(
      """
      hearth.kindlings.sconfigderivation.ConfigReader.derived[hearth.kindlings.sconfigderivation.ScSmartEmail]
      """
    ).check(
      "Cannot construct hearth.kindlings.sconfigderivation.ScSmartEmail",
      "primary constructor is not accessible here, so a ConfigReader cannot be derived"
    )
  }

  test("a private constructor, derived inside the companion: the companion's instance is used for a field") {
    val value = ScUserWithCompanionEmail("Ann", ScCompanionEmail("a@b.c"))
    val written = ConfigWriter.derived[ScUserWithCompanionEmail].to(value)
    ConfigReader.derived[ScUserWithCompanionEmail].from(written) ==> Right(value)
  }

  test("a private[pkg] constructor, derived inside the package") {
    val value = new ScPackageEmail("a@b.c")
    val written = ConfigWriter.derived[ScPackageEmail].to(value)
    ConfigReader.derived[ScPackageEmail].from(written) ==> Right(value)
  }
}
