package hearth.kindlings.circederivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.EncoderMacros
import io.circe.{Encoder, Json}

private[circederivation] trait KindlingsEncoderCompanionCompat extends KindlingsEncoderCompanionPlatform {
  this: KindlingsEncoder.type =>

  @CrossMacro
  def deriveAsObject[A](implicit config: Configuration): Encoder.AsObject[A] =
    CrossMacroBundle[EncoderMacros](_.deriveAsObject[A](config))

  /** Explicit unwrapping (generic-extras' `deriveUnwrapped*`): a case class with exactly one field is coded as that
    * field's JSON. Automatic unwrapping only applies to `AnyVal` value classes.
    */
  @CrossMacro
  def deriveUnwrapped[A](implicit config: Configuration): KindlingsEncoder[A] =
    CrossMacroBundle[EncoderMacros](_.deriveUnwrapped[A](config))

  @CrossMacro
  def encode[A](value: A)(implicit config: Configuration): Json =
    CrossMacroBundle[EncoderMacros](_.encode[A](value)(config))

  @CrossMacro
  implicit def derived[A](implicit config: Configuration): KindlingsEncoder[A] =
    CrossMacroBundle[EncoderMacros](_.derived[A](config))
}
