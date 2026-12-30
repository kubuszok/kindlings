package hearth.kindlings.yamlderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.yamlderivation.{KindlingsYamlCodec, YamlConfig}
import hearth.std.StdExtensions

/** Entry points of the codec macros, apart from [[CodecMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[yamlderivation] trait CodecMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & LoadStandardExtensionsOnce & EncoderMacrosImpl &
    DecoderMacrosImpl & CodecMacrosImpl =>

  def derived[A: Type](config: Expr[YamlConfig]): Expr[KindlingsYamlCodec[A]] = deriveCodecTypeClass[A](config)
}
