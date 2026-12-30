package hearth.kindlings.diffderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.DiffMacrosImpl

private[diffderivation] trait DiffCompanionCompat { this: Diff.type =>

  @CrossMacro
  implicit def derived[A]: Diff[A] = CrossMacroBundle[DiffMacrosImpl](_.deriveTypeClass[A])
}
