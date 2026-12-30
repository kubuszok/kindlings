package hearth.kindlings.optics

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.ModifyMacrosImpl

/** Curries the explicit root type `T` of `modifyLens[T](_.a.b)`, leaving the focused type `Foc` to be inferred from the
  * path lambda.
  */
final class ModifyLensFactory[T] {
  // The focused type is named `Foc` (not `U`) to avoid shadowing the `Universe`-typed `U` the Scala 2 `WeakTypeTag`
  // materializer introduces into this method's generated body.
  @CrossMacro
  def apply[Foc](path: ModifyPath[T, Foc]): PathLazyModify[T, Foc] =
    CrossMacroBundle[ModifyMacrosImpl](_.modifyLensPath[T, Foc](path))
}

/** Curries the explicit root type `T` of `modifyAllLens[T](_.a, _.b)`. */
final class ModifyAllLensFactory[T] {
  @CrossMacro
  def apply[Foc](path: ModifyPath[T, Foc], paths: ModifyPath[T, Foc]*): PathLazyModify[T, Foc] =
    CrossMacroBundle[ModifyMacrosImpl](_.modifyAllLensPaths[T, Foc](path, paths))
}

object syntax extends OpticsSyntax
