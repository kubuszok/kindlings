package hearth.kindlings.sconfigderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.ReaderMacrosImpl

private[sconfigderivation] trait ConfigReaderCompanionCompat { this: ConfigReader.type =>

  @CrossMacro
  given derived[A](using config: SConfig): ConfigReader[A] =
    CrossMacroBundle[ReaderMacrosImpl](_.deriveReaderTypeClass[A](config))
}
