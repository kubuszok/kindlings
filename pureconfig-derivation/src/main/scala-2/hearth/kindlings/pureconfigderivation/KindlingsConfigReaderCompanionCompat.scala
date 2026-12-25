package hearth.kindlings.pureconfigderivation

import hearth.MacroAdapters
import internal.compiletime.ReaderMacros

@MacroAdapters
private[pureconfigderivation] trait KindlingsConfigReaderCompanionCompat { this: KindlingsConfigReader.type =>

  implicit def derived[A](implicit config: PureConfig): KindlingsConfigReader[A] =
    MacroAdapters.forward[ReaderMacros]("deriveReaderTypeClass")
}
