package hearth.kindlings.circederivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.DecoderMacrosImpl
import io.circe.{Decoder, DecodingFailure, Json}

private[circederivation] trait KindlingsDecoderCompanionCompat {
  this: KindlingsDecoder.type =>

  @CrossMacro
  def decode[A](json: Json)(implicit config: Configuration): Either[DecodingFailure, A] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveInlineDecode[A](json)(config))

  /** A decoder of patches for a case class, like circe-generic's `deriveFor[A].patch`: each field is optional, an
    * absent or `null` key keeps the original value, and a value of the wrong type fails at decode time.
    */
  @CrossMacro
  def patch[A](implicit config: Configuration): Decoder[A => A] =
    CrossMacroBundle[DecoderMacrosImpl](_.derivePatchDecoderTypeClass[A](config))

  /** A decoder of a case class with some fields supplied later, like circe-generic's `deriveFor[F].incomplete` and
    * generic-extras' `deriveConfiguredFor[F].incomplete`: `F` is a function type `(P1, ..., Pn) => C`, each `Pi` stands
    * for the first remaining field of `C` of that type, and the other fields are decoded from the JSON object.
    * {{{
    * case class Qux(i: Int, a: String, j: Int)
    * val decoder: Decoder[Int => Qux] = KindlingsDecoder.incomplete[Int => Qux] // `i` is supplied later
    * }}}
    */
  @CrossMacro
  def incomplete[F](implicit config: Configuration): Decoder[F] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveIncompleteDecoderTypeClass[F](config))

  /** Explicit unwrapping (generic-extras' `deriveUnwrapped*`): a case class with exactly one field is coded as that
    * field's JSON. Automatic unwrapping only applies to `AnyVal` value classes.
    */
  @CrossMacro
  def deriveUnwrapped[A](implicit config: Configuration): KindlingsDecoder[A] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveUnwrappedDecoderTypeClass[A](config))

  @CrossMacro
  implicit def derived[A](implicit config: Configuration): KindlingsDecoder[A] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveDecoderTypeClass[A](config))
}
