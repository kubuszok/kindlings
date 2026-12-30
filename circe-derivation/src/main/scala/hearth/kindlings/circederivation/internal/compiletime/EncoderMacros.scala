package hearth.kindlings.circederivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.circederivation.{Configuration, KindlingsEncoder, KindlingsEncoderAsObject}
import hearth.std.StdExtensions
import io.circe.Json

/** Entry points of the encoder macros, apart from [[EncoderMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[circederivation] trait EncoderMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & LoadStandardExtensionsOnce & SemiEvalConfigPlatform &
    EncoderMacrosImpl =>

  def encode[A: Type](value: Expr[A])(config: Expr[Configuration]): Expr[Json] = deriveInlineEncode[A](value, config)

  def derived[A: Type](config: Expr[Configuration]): Expr[KindlingsEncoder[A]] = deriveEncoderTypeClass[A](config)

  def deriveAsObject[A: Type](config: Expr[Configuration]): Expr[KindlingsEncoderAsObject[A]] =
    deriveEncoderAsObjectTypeClass[A](config)

  def deriveUnwrapped[A: Type](config: Expr[Configuration]): Expr[KindlingsEncoder[A]] =
    deriveUnwrappedEncoderTypeClass[A](config)
}
