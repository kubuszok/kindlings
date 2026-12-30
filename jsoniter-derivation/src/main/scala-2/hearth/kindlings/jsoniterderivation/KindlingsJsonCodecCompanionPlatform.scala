package hearth.kindlings.jsoniterderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacrosImpl

private[jsoniterderivation] trait KindlingsJsonCodecCompanionPlatform { this: KindlingsJsonCodec.type =>

  @CrossMacro
  implicit def derived[A](implicit config: JsoniterConfig): KindlingsJsonCodec[A] =
    CrossMacroBundle[CodecMacrosImpl](_.deriveJsonCodecBound[A](config))
}
