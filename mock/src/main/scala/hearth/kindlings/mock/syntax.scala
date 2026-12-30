package hearth.kindlings.mock

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.MockMacrosImpl

/** Faithful ScalaMock-style expectation DSL: `(m.method _).expects(args...).returning(value)`.
  *
  * Import `hearth.kindlings.mock.syntax._` to enable it. The expectation is registered on the [[MockContext]] that is
  * implicitly in scope (the same one the mock was created with), so it composes with the name-keyed
  * [[MockContext.expecting]] API.
  */
object syntax {

  implicit class MockFunctionOps(val f: Any) {
    @CrossMacro
    def expects(args: Any*): CallHandler = CrossMacroBundle[MockMacrosImpl](_.expectsType(f, args))
    @CrossMacro
    def when(args: Any*): CallHandler = CrossMacroBundle[MockMacrosImpl](_.whenType(f, args))
    @CrossMacro
    def verify(args: Any*): VerifyTarget = CrossMacroBundle[MockMacrosImpl](_.verifyType(f, args))
  }
}
