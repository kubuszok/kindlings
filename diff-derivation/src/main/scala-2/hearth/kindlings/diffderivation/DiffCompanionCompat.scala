package hearth.kindlings.diffderivation

import hearth.MacroAdapters
import internal.compiletime.DiffMacros

@MacroAdapters
private[diffderivation] trait DiffCompanionCompat { this: Diff.type =>

  implicit def derived[A]: Diff[A] = MacroAdapters.forward[DiffMacros]("deriveTypeClass")
}
