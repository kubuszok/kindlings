package hearth.kindlings.circederivation

import hearth.MacroAdapters
import internal.compiletime.EncoderMacros
import io.circe.{Encoder, Json}
import scala.language.experimental.macros

@MacroAdapters
private[circederivation] trait KindlingsEncoderCompanionCompat { this: KindlingsEncoder.type =>

  def deriveAsObject[A](implicit config: Configuration): Encoder.AsObject[A] =
    MacroAdapters.forward[EncoderMacros]("deriveEncoderAsObjectTypeClass")

  /** Explicit unwrapping (generic-extras' `deriveUnwrapped*`): a case class with exactly one field is coded as that
    * field's JSON. Automatic unwrapping only applies to `AnyVal` value classes.
    */
  def deriveUnwrapped[A](implicit config: Configuration): KindlingsEncoder[A] =
    MacroAdapters.forward[EncoderMacros]("deriveUnwrappedEncoderTypeClass")

  def encode[A](value: A)(implicit config: Configuration): Json =
    MacroAdapters.forward[EncoderMacros]("deriveInlineEncode")

  implicit def derived[A](implicit config: Configuration): KindlingsEncoder[A] =
    MacroAdapters.forward[EncoderMacros]("deriveEncoderTypeClass")
}
