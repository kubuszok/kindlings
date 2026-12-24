package hearth.kindlings.sconfigderivation

import hearth.MacroAdapters
import internal.compiletime.ReaderMacros

@MacroAdapters
private[sconfigderivation] trait ConfigReaderCompanionCompat { this: ConfigReader.type =>

  inline given derived[A](using config: SConfig): ConfigReader[A] =
    MacroAdapters.forward[ReaderMacros]("deriveReaderTypeClass")
}
