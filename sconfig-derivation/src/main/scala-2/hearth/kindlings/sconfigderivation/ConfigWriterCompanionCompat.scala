package hearth.kindlings.sconfigderivation

import hearth.MacroAdapters
import internal.compiletime.WriterMacros

@MacroAdapters
private[sconfigderivation] trait ConfigWriterCompanionCompat { this: ConfigWriter.type =>

  def derived[A](implicit config: SConfig): ConfigWriter[A] =
    MacroAdapters.forward[WriterMacros]("deriveWriterTypeClass")
}
