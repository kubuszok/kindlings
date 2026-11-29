package hearth.kindlings.di

/** macwire's most common style: strict `val`s in an object, wired from each other while the object is initialized.
  * Mirrors macwire's `simpleValsInObject` test case on a top-level object (the ported case uses a local one).
  */
object StrictValsInObjectSpec {
  final class SA()
  final class SB()
  final class SC(val a: SA, val b: SB)
  final class SD(val c: SC, val b: SB)

  object Module {
    val a: SA = new SA()
    val b: SB = new SB()
    val c: SC = DI.wire[SC]
  }

  // the same without type ascriptions (macwire's style; on Scala 2 the member holding the `wire` and its untyped
  // siblings are being typed during the expansion)
  object UntypedModule {
    val a = new SA()
    val b = new SB()
    val c = DI.wire[SC]
  }

  // untyped members whose `wire` calls need each other: on Scala 2, while `a` is typed (expanding `wire[SA]`), the type
  // of `c` must not be inferred (that would expand `wire[SC]`, which needs `a`), and the other way around
  object UntypedSiblings {
    lazy val a = DI.wire[SA]
    lazy val b = DI.wire[SB]
    lazy val c = DI.wire[SC]
    lazy val d = DI.wire[SD]
  }

  // the same declared in the reverse order of the dependencies
  object UntypedSiblingsReversed {
    lazy val d = DI.wire[SD]
    lazy val c = DI.wire[SC]
    lazy val b = DI.wire[SB]
    lazy val a = DI.wire[SA]
  }

  // strict vals in a class, wired from each other
  final class UntypedSiblingsInClass {
    val a = DI.wire[SA]
    val b = DI.wire[SB]
    val c = DI.wire[SC]
  }

  // untyped `def`s holding a `wire`, wired from their parameters, from each other and from untyped siblings; a parameter
  // shadows a member of the same type (on Scala 2 the parameters of a `def` being typed are read from its definition).
  object UntypedDefs {
    def make(b: SB) = DI.wire[SC]
    def makeWithA(a: SA, b: SB) = DI.wire[SC]
    def makeD(c: SC) = DI.wire[SD]
    def theB = DI.wire[SB]
    lazy val a = DI.wire[SA]
  }

  // the same, with the members declared before the untyped `def`s that need them (on Scala 2, listing the members does
  // not infer the result type of an untyped `def` since Hearth #438)
  object UntypedDefsAfter {
    lazy val a = DI.wire[SA]
    def theB = DI.wire[SB]
    def make(b: SB) = DI.wire[SC]
    def makeD(c: SC) = DI.wire[SD]
  }

  trait UntypedDefsInTrait {
    def theA = DI.wire[SA]
    def theB = DI.wire[SB]
    def theC = DI.wire[SC]
  }
}

final class StrictValsInObjectSpec extends hearth.MacroSuite {
  import StrictValsInObjectSpec.*

  test("wires strict vals of an object during its initialization") {
    assert(Module.c.a eq Module.a)
    assert(Module.c.b eq Module.b)
  }

  test("wires untyped strict vals of an object during its initialization") {
    assert(UntypedModule.c.a eq UntypedModule.a)
    assert(UntypedModule.c.b eq UntypedModule.b)
  }

  test("wires untyped members from each other") {
    assert(UntypedSiblings.c.a eq UntypedSiblings.a)
    assert(UntypedSiblings.c.b eq UntypedSiblings.b)
    assert(UntypedSiblings.d.c eq UntypedSiblings.c)
    assert(UntypedSiblings.d.b eq UntypedSiblings.b)
  }

  test("wires untyped members from each other, declared in the reverse order") {
    assert(UntypedSiblingsReversed.c.a eq UntypedSiblingsReversed.a)
    assert(UntypedSiblingsReversed.d.c eq UntypedSiblingsReversed.c)
    assert(UntypedSiblingsReversed.d.b eq UntypedSiblingsReversed.b)
  }

  test("wires untyped strict vals of a class from each other") {
    val module = new UntypedSiblingsInClass
    assert(module.c.a eq module.a)
    assert(module.c.b eq module.b)
  }

  test("wires untyped defs from each other and from their parameters") {
    val b = new SB
    val c = UntypedDefs.make(b)
    assert(c.a eq UntypedDefs.a)
    assert(c.b eq b)
    val d = UntypedDefs.makeD(c)
    assert(d.c eq c)
    assert(d.b ne b) // `theB` builds a new SB on each call
    val a = new SA
    assert(UntypedDefs.makeWithA(a, b).a eq a)
  }

  test("wires untyped defs that need members declared before them") {
    val b = new SB
    val c = UntypedDefsAfter.make(b)
    assert(c.a eq UntypedDefsAfter.a)
    assert(c.b eq b)
    assert(UntypedDefsAfter.makeD(c).c eq c)
  }

  test("wires untyped defs of a trait from each other") {
    val c = (new UntypedDefsInTrait {}).theC
    assert(c.a ne null)
    assert(c.b ne null)
  }
}
