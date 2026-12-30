package hearth.kindlings.xmlderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.xmlderivation.{KindlingsXmlDecoder, XmlConfig, XmlDecodingError}
import hearth.std.StdExtensions

/** Entry points of the decoder macros, apart from [[DecoderMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[xmlderivation] trait DecoderMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & DecoderMacrosImpl =>

  def decode[A: Type](elem: Expr[scala.xml.Elem])(config: Expr[XmlConfig]): Expr[Either[XmlDecodingError, A]] =
    deriveInlineDecode[A](elem, config)

  def fromXmlString[A: Type](xml: Expr[String])(config: Expr[XmlConfig]): Expr[Either[XmlDecodingError, A]] =
    deriveInlineFromXmlString[A](xml, config)

  def fromXmlStringOps[A: Type](xml: Expr[String], config: Expr[XmlConfig]): Expr[Either[XmlDecodingError, A]] =
    deriveInlineFromXmlString[A](xml, config)

  def derived[A: Type](config: Expr[XmlConfig]): Expr[KindlingsXmlDecoder[A]] = deriveDecoderTypeClass[A](config)
}
