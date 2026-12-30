package hearth.kindlings.pureconfigderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.ConvertMacrosImpl

private[pureconfigderivation] trait KindlingsConfigConvertCompanionCompat { this: KindlingsConfigConvert.type =>

  @CrossMacro
  implicit def derived[A](implicit config: PureConfig): KindlingsConfigConvert[A] =
    CrossMacroBundle[ConvertMacrosImpl](_.deriveConvertTypeClass[A](config))
}
