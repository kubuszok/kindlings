package hearth.kindlings.pureconfigderivation

import hearth.MacroAdapters
import internal.compiletime.ConvertMacros

import scala.language.experimental.macros

@MacroAdapters
private[pureconfigderivation] trait KindlingsConfigConvertCompanionCompat { this: KindlingsConfigConvert.type =>

  implicit def derived[A](implicit config: PureConfig): KindlingsConfigConvert[A] =
    MacroAdapters.forward[ConvertMacros]("deriveConvertTypeClass")
}
