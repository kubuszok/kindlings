package hearth.kindlings.sconfigderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.WriterMacrosImpl

private[sconfigderivation] trait ConfigWriterCompanionCompat { this: ConfigWriter.type =>

  @CrossMacro
  given derived[A](using config: SConfig): ConfigWriter[A] =
    CrossMacroBundle[WriterMacrosImpl](_.deriveWriterTypeClass[A](config))
}
