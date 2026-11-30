package hearth.kindlings.catsderivation

import hearth.MacroSuite
import hearth.kindlings.catsderivation.extensions.*

/** A smart constructor guards the invariant: nothing outside the companion may call the constructor. */
final case class CatsSmartCount private (value: Int)
object CatsSmartCount {
  def from(i: Int): Option[CatsSmartCount] = if (i >= 0) Some(new CatsSmartCount(i)) else None
}

/** Derived inside the companion, where the private constructor is accessible. */
final case class CatsCompanionCount private (value: Int)
object CatsCompanionCount {
  def apply(i: Int): CatsCompanionCount = new CatsCompanionCount(i)
  implicit val monoid: cats.kernel.Monoid[CatsCompanionCount] = cats.kernel.Monoid.derived[CatsCompanionCount]
}

/** Accessible from the whole package (where the specs are). */
final case class CatsPackageCount private[catsderivation] (value: Int)

final case class CatsWithCompanionCount(name: String, count: CatsCompanionCount)

final class InaccessibleConstructorSpec extends MacroSuite {

  group("a private constructor, derived outside the companion: a clear derivation error") {

    test("Semigroup") {
      compileErrors(
        """
        import hearth.kindlings.catsderivation.extensions.*
        cats.kernel.Semigroup.derived[hearth.kindlings.catsderivation.CatsSmartCount]
        """
      ).check(
        "Cannot construct hearth.kindlings.catsderivation.CatsSmartCount",
        "primary constructor is not accessible here, so a Semigroup cannot be derived"
      )
    }

    test("Monoid") {
      compileErrors(
        """
        import hearth.kindlings.catsderivation.extensions.*
        cats.kernel.Monoid.derived[hearth.kindlings.catsderivation.CatsSmartCount]
        """
      ).check(
        "hearth.kindlings.catsderivation.CatsSmartCount",
        "primary constructor is not accessible here"
      )
    }

    test("Empty") {
      compileErrors(
        """
        import hearth.kindlings.catsderivation.extensions.*
        alleycats.Empty.derived[hearth.kindlings.catsderivation.CatsSmartCount]
        """
      ).check(
        "Cannot construct hearth.kindlings.catsderivation.CatsSmartCount",
        "primary constructor is not accessible here, so an Empty cannot be derived"
      )
    }

    test("Show and Eq only read fields, so they are still derived") {
      val x = CatsSmartCount.from(1).get
      cats.Show.derived[CatsSmartCount].show(x) ==> "CatsSmartCount(value = 1)"
      cats.kernel.Eq.derived[CatsSmartCount].eqv(x, x) ==> true
    }
  }

  test("a private constructor, derived inside the companion: the companion's instance is used for a field") {
    val monoid = cats.kernel.Monoid.derived[CatsWithCompanionCount]
    monoid.combine(
      CatsWithCompanionCount("a", CatsCompanionCount(1)),
      CatsWithCompanionCount("b", CatsCompanionCount(2))
    ) ==>
      CatsWithCompanionCount("ab", CatsCompanionCount(3))
  }

  test("a private[pkg] constructor, derived inside the package") {
    val monoid = cats.kernel.Monoid.derived[CatsPackageCount]
    monoid.combine(new CatsPackageCount(1), new CatsPackageCount(2)) ==> new CatsPackageCount(3)
    monoid.empty ==> new CatsPackageCount(0)
  }
}
