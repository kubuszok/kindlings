package hearth.kindlings.ubjsonderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacros

private[ubjsonderivation] trait UBJsonValueCodecCompanionCompat {
  this: UBJsonValueCodec.type =>

  @CrossMacro
  implicit def derived[A](implicit config: UBJsonConfig): UBJsonValueCodec[A] =
    CrossMacroBundle[CodecMacros](_.derived[A](config))
}
