package hearth.kindlings.mock

/** ScalaMock's `MockTest` "mock an embedded trait" (a member whose type is an inner trait of the mocked trait). Scala 3
  * only for now: on Scala 2 it does not compile yet, which `EmbeddedTraitMockSpec` (shared) asserts.
  */
final class EmbeddedTraitMockScala3Spec extends hearth.MacroSuite {
  import ScalaMockParitySpec.WithEmbedded

  test("mock an embedded trait (members typed with an inner trait of the mocked trait)") {
    implicit val ctx: MockContext = new MockContext
    val m = Mock.mock[WithEmbedded]
    val e = Mock.mock[m.Embedded]
    val _ = ctx.expecting("referencesEmbedded").returning(e)
    val _ = ctx.expecting("m", 42, 1.23).returning("a return value")
    assert(m.referencesEmbedded() eq e)
    e.m(42, 1.23) ==> "a return value"
    ctx.verifyExpectations()
  }
}
