package hearth.kindlings.pureconfigderivation

import hearth.MacroSuite
import pureconfig.{ConfigCursor, ConfigReader}

/** A smart constructor guards the invariant: nothing outside the companion may call the constructor. */
final case class PcSmartEmail private (value: String)
object PcSmartEmail {
  def from(s: String): Option[PcSmartEmail] = if (s.contains("@")) Some(new PcSmartEmail(s)) else None
}

/** Derived inside the companion, where the private constructor is accessible. */
final case class PcCompanionEmail private (value: String)
object PcCompanionEmail {
  def apply(s: String): PcCompanionEmail = new PcCompanionEmail(s)
  implicit val reader: ConfigReader[PcCompanionEmail] = KindlingsConfigReader.derived[PcCompanionEmail]
}

/** Accessible from the whole package (where the specs are). */
final case class PcPackageEmail private[pureconfigderivation] (value: String)

final case class PcUserWithCompanionEmail(name: String, email: PcCompanionEmail)

final class InaccessibleConstructorSpec extends MacroSuite {

  test("a private constructor, derived outside the companion: a clear derivation error") {
    compileErrors(
      """
      hearth.kindlings.pureconfigderivation.KindlingsConfigReader.derived[hearth.kindlings.pureconfigderivation.PcSmartEmail]
      """
    ).check(
      "Cannot construct hearth.kindlings.pureconfigderivation.PcSmartEmail",
      "primary constructor is not accessible here, so a ConfigReader cannot be derived"
    )
  }

  test("a private constructor, derived inside the companion: the companion's instance is used for a field") {
    val value = PcUserWithCompanionEmail("Ann", PcCompanionEmail("a@b.c"))
    val written = KindlingsConfigWriter.derived[PcUserWithCompanionEmail].to(value)
    KindlingsConfigReader.derived[PcUserWithCompanionEmail].from(ConfigCursor(written, Nil)) ==> Right(value)
  }

  test("a private[pkg] constructor, derived inside the package") {
    val value = new PcPackageEmail("a@b.c")
    val written = KindlingsConfigWriter.derived[PcPackageEmail].to(value)
    KindlingsConfigReader.derived[PcPackageEmail].from(ConfigCursor(written, Nil)) ==> Right(value)
  }
}
