package hearth.kindlings.ubjsonderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.ubjsonderivation.{UBJsonConfig, UBJsonValueCodec}
import hearth.std.StdExtensions

/** Entry points of the codec macros, apart from [[CodecMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[ubjsonderivation] trait CodecMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & ConfigBinding & CodecMacrosPlatform =>

  def derived[A: Type](config: Expr[UBJsonConfig]): Expr[UBJsonValueCodec[A]] =
    withConfigBound(config)(deriveCodecTypeClass[A](_))
}
