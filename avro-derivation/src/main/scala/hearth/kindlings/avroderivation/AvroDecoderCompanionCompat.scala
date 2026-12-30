package hearth.kindlings.avroderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.DecoderMacrosImpl

private[avroderivation] trait AvroDecoderCompanionCompat { this: AvroDecoder.type =>

  @CrossMacro
  def decode[A](value: Any)(implicit config: AvroConfig): A =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveInlineDecodeEntryPoint[A](value)(config))

  @CrossMacro
  implicit def derived[A](implicit config: AvroConfig): AvroDecoder[A] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveDecoderEntryPoint[A](config))
}
