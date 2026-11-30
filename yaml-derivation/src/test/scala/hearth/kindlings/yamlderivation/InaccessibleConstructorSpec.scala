package hearth.kindlings.yamlderivation

import hearth.MacroSuite

/** A smart constructor guards the invariant: nothing outside the companion may call the constructor. */
final case class YamlSmartEmail private (value: String)
object YamlSmartEmail {
  def from(s: String): Option[YamlSmartEmail] = if (s.contains("@")) Some(new YamlSmartEmail(s)) else None
}

/** Derived inside the companion, where the private constructor is accessible. */
final case class YamlCompanionEmail private (value: String)
object YamlCompanionEmail {
  def apply(s: String): YamlCompanionEmail = new YamlCompanionEmail(s)
  implicit val decoder: KindlingsYamlDecoder[YamlCompanionEmail] = KindlingsYamlDecoder.derived[YamlCompanionEmail]
}

/** Accessible from the whole package (where the specs are). */
final case class YamlPackageEmail private[yamlderivation] (value: String)

final case class YamlUserWithCompanionEmail(name: String, email: YamlCompanionEmail)

final class InaccessibleConstructorSpec extends MacroSuite {

  test("a private constructor, derived outside the companion: a clear derivation error") {
    compileErrors(
      """
      hearth.kindlings.yamlderivation.KindlingsYamlDecoder.derived[hearth.kindlings.yamlderivation.YamlSmartEmail]
      """
    ).check(
      "Cannot construct hearth.kindlings.yamlderivation.YamlSmartEmail",
      "primary constructor is not accessible here, so a YamlDecoder cannot be derived"
    )
  }

  test("a private constructor, derived inside the companion: the companion's instance is used for a field") {
    val value = YamlUserWithCompanionEmail("Ann", YamlCompanionEmail("a@b.c"))
    KindlingsYamlDecoder.decode[YamlUserWithCompanionEmail](KindlingsYamlEncoder.encode(value)) ==> Right(value)
  }

  test("a private[pkg] constructor, derived inside the package") {
    val value = new YamlPackageEmail("a@b.c")
    KindlingsYamlDecoder.decode[YamlPackageEmail](KindlingsYamlEncoder.encode(value)) ==> Right(value)
  }
}
