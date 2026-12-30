package hearth.kindlings.circederivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.circederivation.{Configuration, KindlingsCodecAsObject}
import hearth.std.StdExtensions

/** Entry points of the codec macros, apart from [[CodecMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[circederivation] trait CodecMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & LoadStandardExtensionsOnce & SemiEvalConfigPlatform &
    EncoderMacrosImpl & DecoderMacrosImpl & CodecMacrosImpl =>

  def derived[A: Type](config: Expr[Configuration]): Expr[KindlingsCodecAsObject[A]] =
    deriveCodecAsObjectTypeClass[A](config)
}
