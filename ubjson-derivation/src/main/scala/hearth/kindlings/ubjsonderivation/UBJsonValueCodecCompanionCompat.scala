package hearth.kindlings.ubjsonderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacrosImpl

private[ubjsonderivation] trait UBJsonValueCodecCompanionCompat {
  this: UBJsonValueCodec.type =>

  @CrossMacro
  implicit def derived[A](implicit config: UBJsonConfig): UBJsonValueCodec[A] =
    CrossMacroBundle[CodecMacrosImpl](_.deriveCodecBound[A](config))
}
