package hearth.kindlings.catstaglessderivation

import hearth.MacroSuite

/** Shapes from cats-tagless' own test suites that cats-tagless derives but Kindlings cannot yet, because of Hearth gaps
  * (`docs/research/hearth-gap-cats-tagless-trait-algebras.md`, listed as Gap in `docs/user-guide/feature-parity.md`).
  * Each test asserts today's compile error: when Hearth fixes the gap the test fails, so the shape gets a real test and
  * the docs get updated.
  */
final class KnownGapsSpec extends MacroSuite {

  private def assertGap(errors: String): Unit =
    assert(errors.nonEmpty, "derivation now compiles: move the case to UpstreamParitySpec and update feature-parity.md")

  test("refined algebras with type members (autoFunctorKTests.AlgWithTypeMember) - Hearth gap 4") {
    assertGap(compileErrors("KindlingsFunctorK.derived[UpstreamAlgebras.AlgWithTypeMemberString]"))
    assertGap(compileErrors("KindlingsInvariantK.derived[UpstreamAlgebras.AlgWithTypeBoundB]"))
    assertGap(compileErrors("KindlingsFunctorK.derived[UpstreamAlgebras.AlgWithAbstractTypeClassShow]"))
  }

  test("dependent method types (autoApplyKTests.AlgWithDependentType) - Hearth gap 3") {
    assertGap(compileErrors("KindlingsApplyK.derived[UpstreamAlgebras.AlgWithDependentType]"))
  }

  test(
    "a kind-projector lambda of an algebra with extra type parameters (AlgWithExtraTP[*[_], String]) - gap 5".ignoreOnScala3
  ) {
    // Scala 2 only (the kind-projector syntax). A lambda applied inside a cross-quote is not supported by Hearth by
    // design (its cross-quotes guide); a named alias (`AlgWithExtraTPString`) is, see ExtraTypeParamsScala2Spec. The same
    // lambda is what Scala 2 infers for `val f: FunctorK[AlgWithExtraTPString] = KindlingsFunctorK.derived` (no explicit
    // type argument): that fails with "Any does not take type parameters" in a real compilation only, which
    // `compileErrors` cannot see.
    assertGap(compileErrors("KindlingsFunctorK.derived[UpstreamAlgebras.AlgWithExtraTP[*[_], String]]"))
  }

  test(
    "the named alias of an algebra with extra type parameters as the explicit type argument - gap 5".ignoreOnScala2_13
  ) {
    // Scala 3: `AnonymousInstance` emits `new AlgWithExtraTPString[[A] =>> Any]` (the alias, not the class it stands
    // for). From the expected type the same alias derives (ExtraTypeParamsSpec); on Scala 2 this explicit form is the one
    // that works (ExtraTypeParamsScala2Spec).
    assertGap(compileErrors("KindlingsFunctorK.derived[UpstreamAlgebras.AlgWithExtraTPString]"))
  }
}
