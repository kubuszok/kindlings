package hearth.kindlings.di

/** macwire's most common style: strict `val`s in an object, wired from each other while the object is initialized.
  * Mirrors macwire's `simpleValsInObject` test case on a top-level object (the ported case uses a local one).
  */
object StrictValsInObjectSpec {
  final class SA()
  final class SB()
  final class SC(val a: SA, val b: SB)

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
}
