package hearth.kindlings.sconfigderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.ReaderMacrosImpl

private[sconfigderivation] trait ConfigReaderCompanionCompat { this: ConfigReader.type =>

  @CrossMacro
  implicit def derived[A](implicit config: SConfig): ConfigReader[A] =
    CrossMacroBundle[ReaderMacrosImpl](_.deriveReaderTypeClass[A](config))
}
