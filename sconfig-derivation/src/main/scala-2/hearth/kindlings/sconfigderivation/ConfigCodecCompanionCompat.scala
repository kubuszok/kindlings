package hearth.kindlings.sconfigderivation

import hearth.MacroAdapters
import internal.compiletime.CodecMacros

@MacroAdapters
private[sconfigderivation] trait ConfigCodecCompanionCompat { this: ConfigCodec.type =>

  def derived[A](implicit config: SConfig): ConfigCodec[A] = MacroAdapters.forward[CodecMacros]("deriveCodecTypeClass")
}
