package hearth.kindlings.pureconfigderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.ReaderMacrosImpl

private[pureconfigderivation] trait KindlingsConfigReaderCompanionCompat { this: KindlingsConfigReader.type =>

  @CrossMacro
  implicit def derived[A](implicit config: PureConfig): KindlingsConfigReader[A] =
    CrossMacroBundle[ReaderMacrosImpl](_.deriveReaderTypeClass[A](config))
}
