package hearth.kindlings.avroderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.EncoderMacrosImpl

private[avroderivation] trait AvroEncoderCompanionCompat { this: AvroEncoder.type =>

  @CrossMacro
  def encode[A](value: A)(implicit config: AvroConfig): Any =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveInlineEncodeEntryPoint[A](value)(config))

  @CrossMacro
  implicit def derived[A](implicit config: AvroConfig): AvroEncoder[A] =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveEncoderEntryPoint[A](config))
}
