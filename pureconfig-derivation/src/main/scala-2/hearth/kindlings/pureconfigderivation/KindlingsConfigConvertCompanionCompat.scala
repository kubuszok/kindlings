package hearth.kindlings.pureconfigderivation

import hearth.MacroAdapters
import internal.compiletime.ConvertMacros

@MacroAdapters
private[pureconfigderivation] trait KindlingsConfigConvertCompanionCompat { this: KindlingsConfigConvert.type =>

  implicit def derived[A](implicit config: PureConfig): KindlingsConfigConvert[A] =
    MacroAdapters.forward[ConvertMacros]("deriveConvertTypeClass")
}
