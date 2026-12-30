package hearth.kindlings.circederivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.EncoderMacrosImpl
import io.circe.{Encoder, Json}

private[circederivation] trait KindlingsEncoderCompanionCompat {
  this: KindlingsEncoder.type =>

  @CrossMacro
  def deriveAsObject[A](implicit config: Configuration): Encoder.AsObject[A] =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveEncoderAsObjectTypeClass[A](config))

  /** Explicit unwrapping (generic-extras' `deriveUnwrapped*`): a case class with exactly one field is coded as that
    * field's JSON. Automatic unwrapping only applies to `AnyVal` value classes.
    */
  @CrossMacro
  def deriveUnwrapped[A](implicit config: Configuration): KindlingsEncoder[A] =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveUnwrappedEncoderTypeClass[A](config))

  @CrossMacro
  def encode[A](value: A)(implicit config: Configuration): Json =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveInlineEncode[A](value)(config))

  @CrossMacro
  implicit def derived[A](implicit config: Configuration): KindlingsEncoder[A] =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveEncoderTypeClass[A](config))
}
