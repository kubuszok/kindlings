package hearth.kindlings.catstaglessderivation

import cats.tagless.FunctorK
import hearth.MacroSuite

/** Instances for a 100-method trait algebra, derived in a class of their own so their bytecode can be measured. */
object CatsTaglessWideInstances {
  val functorK: FunctorK[WideAlg] = KindlingsFunctorK.derived[WideAlg]
}

/** Guards against generated methods too large to be JIT-compiled and against class files that grow quadratically with
  * the number of methods (see `docs/research/generated-code-audit-2026-11.md`). JVM only: it reads the class files.
  */
final class CatsTaglessBytecodeSizeSpec extends MacroSuite {

  test("no method of the instances derived for a 100-method trait algebra exceeds HotSpot's JIT limit") {
    val sizes = BytecodeSizes.methodSizes(CatsTaglessWideInstances.getClass)
    assert(sizes.map(_._3).sum > 1000, s"expected the derived instances' code, got: $sizes")
    val huge = sizes.filter(_._3 > BytecodeSizes.HugeMethodLimit)
    assert(huge.isEmpty, s"methods larger than ${BytecodeSizes.HugeMethodLimit} B: ${huge.mkString(", ")}")
  }

  test("the classes of the instances derived for a 100-method trait algebra stay linear in the number of methods") {
    val sizes = BytecodeSizes.classFileSizes(CatsTaglessWideInstances.getClass)
    val total = sizes.map(_._2).sum
    assert(total < 64 * 1024, s"class files of $total B in total: ${sizes.mkString(", ")}")
  }

  test("the instance maps every method") {
    val alg = new WideAlgImpl
    val mapped = CatsTaglessWideInstances.functorK.mapK[Option, List](alg)(new cats.arrow.FunctionK[Option, List] {
      def apply[A](fa: Option[A]): List[A] = fa.toList
    })
    mapped.m0(1) ==> List(1)
    mapped.m99(2.5) ==> List(2.5)
  }
}
