package hearth.kindlings.scalacheckderivation

import hearth.MacroSuite
import org.scalacheck.Arbitrary

/** A smart constructor guards the invariant: nothing outside the companion may call the constructor. */
final case class ScSmartCount private (value: Int)
object ScSmartCount {
  def from(i: Int): Option[ScSmartCount] = if (i >= 0) Some(new ScSmartCount(i)) else None
}

/** Derived inside the companion, where the private constructor is accessible. */
final case class ScCompanionCount private (value: Int)
object ScCompanionCount {
  implicit val arbitrary: Arbitrary[ScCompanionCount] = DeriveArbitrary.derived[ScCompanionCount]
}

/** Accessible from the whole package (where the specs are). */
final case class ScPackageCount private[scalacheckderivation] (value: Int)

final case class ScWithCompanionCount(name: String, count: ScCompanionCount)

final class InaccessibleConstructorSpec extends MacroSuite {

  test("a private constructor, derived outside the companion: a clear derivation error for Arbitrary") {
    compileErrors(
      """
      hearth.kindlings.scalacheckderivation.DeriveArbitrary.derived[hearth.kindlings.scalacheckderivation.ScSmartCount]
      """
    ).check(
      "Cannot construct hearth.kindlings.scalacheckderivation.ScSmartCount",
      "primary constructor is not accessible here, so an Arbitrary cannot be derived"
    )
  }

  test("a private constructor, derived outside the companion: a clear derivation error for Shrink") {
    compileErrors(
      """
      hearth.kindlings.scalacheckderivation.DeriveShrink.derived[hearth.kindlings.scalacheckderivation.ScSmartCount]
      """
    ).check(
      "Cannot construct hearth.kindlings.scalacheckderivation.ScSmartCount",
      "primary constructor is not accessible here, so a Shrink cannot be derived"
    )
  }

  test("a private constructor, derived inside the companion: the companion's instance is used for a field") {
    val arb: Arbitrary[ScWithCompanionCount] = DeriveArbitrary.derived[ScWithCompanionCount]
    assert(List.fill(10)(arb.arbitrary.sample).flatten.nonEmpty)
  }

  test("a private[pkg] constructor, derived inside the package") {
    val arb: Arbitrary[ScPackageCount] = DeriveArbitrary.derived[ScPackageCount]
    val samples = List.fill(10)(arb.arbitrary.sample).flatten
    assert(samples.nonEmpty)
  }
}
