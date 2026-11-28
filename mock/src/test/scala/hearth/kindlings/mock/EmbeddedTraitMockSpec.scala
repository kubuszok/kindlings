package hearth.kindlings.mock

/** ScalaMock's `MockTest` "mock an embedded trait": a member whose type is an inner trait of the mocked trait (`def
  * referencesEmbedded(): Embedded`).
  *
  * Works on Scala 3 since Hearth 0.4.5-29 (`EmbeddedTraitMockScala3Spec` runs it). On Scala 2 the stub's body still does
  * not compile: Hearth hands out the override's return type as `WithEmbedded.this.Embedded` (the parent's `this`), which
  * the generated `asInstanceOf` cannot name inside the anonymous class
  * (docs/research/hearth-gap-anonymous-instance-inner-types.md). When this starts compiling, move ScalaMock's test to
  * the shared ScalaMockParitySpec.
  */
final class EmbeddedTraitMockSpec extends hearth.MacroSuite {

  test("mock an embedded trait (path-dependent types): not supported on Scala 2 yet".ignoreOnScala3) {
    val errors: String = compileErrors("""
      implicit val ctx: MockContext = new MockContext
      Mock.mock[ScalaMockParitySpec.WithEmbedded]
    """)
    assert(errors.contains("WithEmbedded.this.Embedded"), errors)
  }
}
