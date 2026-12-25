package hearth.kindlings.scalacheckderivation

import hearth.MacroSuite

/** Instances for a 100-field case class, derived in a class of their own so their bytecode can be measured. */
object ScalaCheckWideInstances {
  val arbitrary: org.scalacheck.Arbitrary[Wide] = DeriveArbitrary.derived[Wide]
  val cogen: org.scalacheck.Cogen[Wide] = DeriveCogen.derived[Wide]
  val shrink: org.scalacheck.Shrink[Wide] = DeriveShrink.derived[Wide]
}

/** Guards against generated methods too large to be JIT-compiled and against class files that grow quadratically with
  * the number of fields (see `docs/research/generated-code-audit-2026-11.md`). JVM only: it reads the class files.
  */
final class ScalaCheckBytecodeSizeSpec extends MacroSuite {

  test("no method of the instances derived for a 100-field case class exceeds HotSpot's JIT limit") {
    val sizes = BytecodeSizes.methodSizes(ScalaCheckWideInstances.getClass)
    assert(sizes.map(_._3).sum > 1000, s"expected the derived instances' code, got: $sizes")
    val huge = sizes.filter(_._3 > BytecodeSizes.HugeMethodLimit)
    assert(huge.isEmpty, s"methods larger than ${BytecodeSizes.HugeMethodLimit} B: ${huge.mkString(", ")}")
  }

  test("the classes of the instances derived for a 100-field case class stay linear in the number of fields") {
    val sizes = BytecodeSizes.classFileSizes(ScalaCheckWideInstances.getClass)
    val total = sizes.map(_._2).sum
    assert(total < 64 * 1024, s"class files of $total B in total: ${sizes.mkString(", ")}")
  }

  test("the instances produce values") {
    val value = ScalaCheckWideInstances.arbitrary.arbitrary.sample
    assert(value.isDefined)
  }
}
