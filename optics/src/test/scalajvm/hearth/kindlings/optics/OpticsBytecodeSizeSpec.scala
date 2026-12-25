package hearth.kindlings.optics

import hearth.MacroSuite

/** Instances for a 100-field case class, derived in a class of their own so their bytecode can be measured. */
object OpticsWideInstances {
  import hearth.kindlings.optics.syntax.*
  def setFirst(wide: Wide): Wide = wide.modify(_.f0).setTo(42)
  def setMiddle(wide: Wide): Wide = wide.modify(_.f50).setTo(7L)
  def setLast(wide: Wide): Wide = wide.modify(_.f95).using(_ + 1.0)
}

/** Guards against generated methods too large to be JIT-compiled and against class files that grow quadratically with
  * the number of fields (see `docs/research/generated-code-audit-2026-11.md`). JVM only: it reads the class files.
  */
final class OpticsBytecodeSizeSpec extends MacroSuite {

  test("no method of the instances derived for a 100-field case class exceeds HotSpot's JIT limit") {
    val sizes = BytecodeSizes.methodSizes(OpticsWideInstances.getClass)
    assert(sizes.map(_._3).sum > 1000, s"expected the derived instances' code, got: $sizes")
    val huge = sizes.filter(_._3 > BytecodeSizes.HugeMethodLimit)
    assert(huge.isEmpty, s"methods larger than ${BytecodeSizes.HugeMethodLimit} B: ${huge.mkString(", ")}")
  }

  test("the classes of the instances derived for a 100-field case class stay linear in the number of fields") {
    val sizes = BytecodeSizes.classFileSizes(OpticsWideInstances.getClass)
    val total = sizes.map(_._2).sum
    assert(total < 32 * 1024, s"class files of $total B in total: ${sizes.mkString(", ")}")
  }

  test("the modifications change only their field") {
    val value = Wide(
      f0 = 1,
      f1 = "s",
      f2 = 2L,
      f3 = Some("o"),
      f4 = List(3),
      f5 = 4.5,
      f6 = 1,
      f7 = "s",
      f8 = 2L,
      f9 = Some("o"),
      f10 = List(3),
      f11 = 4.5,
      f12 = 1,
      f13 = "s",
      f14 = 2L,
      f15 = Some("o"),
      f16 = List(3),
      f17 = 4.5,
      f18 = 1,
      f19 = "s",
      f20 = 2L,
      f21 = Some("o"),
      f22 = List(3),
      f23 = 4.5,
      f24 = 1,
      f25 = "s",
      f26 = 2L,
      f27 = Some("o"),
      f28 = List(3),
      f29 = 4.5,
      f30 = 1,
      f31 = "s",
      f32 = 2L,
      f33 = Some("o"),
      f34 = List(3),
      f35 = 4.5,
      f36 = 1,
      f37 = "s",
      f38 = 2L,
      f39 = Some("o"),
      f40 = List(3),
      f41 = 4.5,
      f42 = 1,
      f43 = "s",
      f44 = 2L,
      f45 = Some("o"),
      f46 = List(3),
      f47 = 4.5,
      f48 = 1,
      f49 = "s",
      f50 = 2L,
      f51 = Some("o"),
      f52 = List(3),
      f53 = 4.5,
      f54 = 1,
      f55 = "s",
      f56 = 2L,
      f57 = Some("o"),
      f58 = List(3),
      f59 = 4.5,
      f60 = 1,
      f61 = "s",
      f62 = 2L,
      f63 = Some("o"),
      f64 = List(3),
      f65 = 4.5,
      f66 = 1,
      f67 = "s",
      f68 = 2L,
      f69 = Some("o"),
      f70 = List(3),
      f71 = 4.5,
      f72 = 1,
      f73 = "s",
      f74 = 2L,
      f75 = Some("o"),
      f76 = List(3),
      f77 = 4.5,
      f78 = 1,
      f79 = "s",
      f80 = 2L,
      f81 = Some("o"),
      f82 = List(3),
      f83 = 4.5,
      f84 = 1,
      f85 = "s",
      f86 = 2L,
      f87 = Some("o"),
      f88 = List(3),
      f89 = 4.5,
      f90 = 1,
      f91 = "s",
      f92 = 2L,
      f93 = Some("o"),
      f94 = List(3),
      f95 = 4.5,
      f96 = 1,
      f97 = "s",
      f98 = 2L,
      f99 = Some("o")
    )
    OpticsWideInstances.setFirst(value) ==> value.copy(f0 = 42)
    OpticsWideInstances.setMiddle(value) ==> value.copy(f50 = 7L)
    OpticsWideInstances.setLast(value) ==> value.copy(f95 = 5.5)
  }
}
