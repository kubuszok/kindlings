package hearth.kindlings.xmlderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.xmlderivation.{KindlingsXmlCodec, XmlConfig}
import hearth.std.StdExtensions

/** Entry points of the codec macros, apart from [[CodecMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[xmlderivation] trait CodecMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & EncoderMacrosImpl & DecoderMacrosImpl & CodecMacrosImpl =>

  def derived[A: Type](config: Expr[XmlConfig]): Expr[KindlingsXmlCodec[A]] = deriveCodecTypeClass[A](config)
}
