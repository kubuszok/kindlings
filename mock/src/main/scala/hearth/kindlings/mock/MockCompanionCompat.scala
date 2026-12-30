package hearth.kindlings.mock

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.MockMacrosImpl

private[mock] trait MockCompanionCompat { this: Mock.type =>

  /** Create a mock of `A`. Every abstract member forwards into the implicit [[MockContext]]. */
  @CrossMacro
  def mock[A](implicit ctx: MockContext): A = CrossMacroBundle[MockMacrosImpl](_.mockType[A](ctx))

  /** Create a stub of `A`. Every abstract member returns a default until preset via `when(...)`; calls are recorded for
    * post-hoc `verify(...)`.
    */
  @CrossMacro
  def stub[A](implicit ctx: MockContext): A = CrossMacroBundle[MockMacrosImpl](_.stubType[A](ctx))
}
