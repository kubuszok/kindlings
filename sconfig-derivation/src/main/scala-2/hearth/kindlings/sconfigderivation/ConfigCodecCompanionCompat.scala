package hearth.kindlings.sconfigderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacrosImpl

private[sconfigderivation] trait ConfigCodecCompanionCompat { this: ConfigCodec.type =>

  @CrossMacro
  def derived[A](implicit config: SConfig): ConfigCodec[A] =
    CrossMacroBundle[CodecMacrosImpl](_.deriveCodecTypeClass[A](config))
}
