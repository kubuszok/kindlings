package hearth.kindlings.xmlderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.xmlderivation.{KindlingsXmlEncoder, XmlConfig}
import hearth.std.StdExtensions

/** Entry points of the encoder macros, apart from [[EncoderMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[xmlderivation] trait EncoderMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & EncoderMacrosImpl =>

  def encode[A: Type](value: Expr[A], elementName: Expr[String])(config: Expr[XmlConfig]): Expr[scala.xml.Elem] =
    deriveInlineEncode[A](value, elementName, config)

  def toXmlString[A: Type](value: Expr[A], elementName: Expr[String])(config: Expr[XmlConfig]): Expr[String] =
    deriveInlineToXmlString[A](value, elementName, config)

  def derived[A: Type](config: Expr[XmlConfig]): Expr[KindlingsXmlEncoder[A]] = deriveEncoderTypeClass[A](config)
}
