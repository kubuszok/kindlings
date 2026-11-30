package hearth.kindlings.xmlderivation

import hearth.MacroSuite

/** A smart constructor guards the invariant: nothing outside the companion may call the constructor. */
final case class XmlSmartEmail private (value: String)
object XmlSmartEmail {
  def from(s: String): Option[XmlSmartEmail] = if (s.contains("@")) Some(new XmlSmartEmail(s)) else None
}

/** Derived inside the companion, where the private constructor is accessible. */
final case class XmlCompanionEmail private (value: String)
object XmlCompanionEmail {
  def apply(s: String): XmlCompanionEmail = new XmlCompanionEmail(s)
  implicit val decoder: KindlingsXmlDecoder[XmlCompanionEmail] = KindlingsXmlDecoder.derived[XmlCompanionEmail]
}

/** Accessible from the whole package (where the specs are). */
final case class XmlPackageEmail private[xmlderivation] (value: String)

final case class XmlUserWithCompanionEmail(name: String, email: XmlCompanionEmail)

final class InaccessibleConstructorSpec extends MacroSuite {

  test("a private constructor, derived outside the companion: a clear derivation error") {
    compileErrors(
      """
      hearth.kindlings.xmlderivation.KindlingsXmlDecoder.derived[hearth.kindlings.xmlderivation.XmlSmartEmail]
      """
    ).check(
      "Cannot construct hearth.kindlings.xmlderivation.XmlSmartEmail",
      "primary constructor is not accessible here, so a XmlDecoder cannot be derived"
    )
  }

  test("a private constructor, derived inside the companion: the companion's instance is used for a field") {
    val value = XmlUserWithCompanionEmail("Ann", XmlCompanionEmail("a@b.c"))
    KindlingsXmlDecoder.fromXmlString[XmlUserWithCompanionEmail](KindlingsXmlEncoder.toXmlString(value, "p")) ==> Right(
      value
    )
  }

  test("a private[pkg] constructor, derived inside the package") {
    val value = new XmlPackageEmail("a@b.c")
    KindlingsXmlDecoder.fromXmlString[XmlPackageEmail](KindlingsXmlEncoder.toXmlString(value, "p")) ==> Right(value)
  }
}
