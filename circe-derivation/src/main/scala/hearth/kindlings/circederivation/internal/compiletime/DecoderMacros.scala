package hearth.kindlings.circederivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.circederivation.{Configuration, KindlingsDecoder}
import hearth.std.StdExtensions
import io.circe.{Decoder, DecodingFailure, Json}

/** Entry points of the decoder macros, apart from [[DecoderMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[circederivation] trait DecoderMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & LoadStandardExtensionsOnce & SemiEvalConfigPlatform &
    DecoderMacrosImpl =>

  def decode[A: Type](json: Expr[Json])(config: Expr[Configuration]): Expr[Either[DecodingFailure, A]] =
    deriveInlineDecode[A](json, config)

  def derived[A: Type](config: Expr[Configuration]): Expr[KindlingsDecoder[A]] = deriveDecoderTypeClass[A](config)

  def patch[A: Type](config: Expr[Configuration]): Expr[Decoder[A => A]] = derivePatchDecoderTypeClass[A](config)

  def incomplete[F: Type](config: Expr[Configuration]): Expr[Decoder[F]] = deriveIncompleteDecoderTypeClass[F](config)

  def deriveUnwrapped[A: Type](config: Expr[Configuration]): Expr[KindlingsDecoder[A]] =
    deriveUnwrappedDecoderTypeClass[A](config)
}
