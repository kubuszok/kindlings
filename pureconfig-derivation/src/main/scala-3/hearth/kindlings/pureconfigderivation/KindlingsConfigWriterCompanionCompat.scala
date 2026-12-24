package hearth.kindlings.pureconfigderivation

import hearth.MacroAdapters
import internal.compiletime.WriterMacros

@MacroAdapters
private[pureconfigderivation] trait KindlingsConfigWriterCompanionCompat { this: KindlingsConfigWriter.type =>

  inline given derived[A](using config: PureConfig): KindlingsConfigWriter[A] =
    MacroAdapters.forward[WriterMacros]("deriveWriterTypeClass")
}
