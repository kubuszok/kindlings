package hearth.kindlings.pureconfigderivation

import hearth.MacroAdapters
import internal.compiletime.WriterMacros

@MacroAdapters
private[pureconfigderivation] trait KindlingsConfigWriterCompanionCompat { this: KindlingsConfigWriter.type =>

  implicit def derived[A](implicit config: PureConfig): KindlingsConfigWriter[A] =
    MacroAdapters.forward[WriterMacros]("deriveWriterTypeClass")
}
