package hearth.kindlings.yamlderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.yamlderivation.{KindlingsYamlEncoder, YamlConfig}
import hearth.std.StdExtensions
import org.virtuslab.yaml.Node

/** Entry points of the encoder macros, apart from [[EncoderMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[yamlderivation] trait EncoderMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & LoadStandardExtensionsOnce & EncoderMacrosImpl =>

  def encode[A: Type](value: Expr[A])(config: Expr[YamlConfig]): Expr[Node] = deriveInlineEncode[A](value, config)

  def toYamlString[A: Type](value: Expr[A])(config: Expr[YamlConfig]): Expr[String] =
    deriveInlineToYamlString[A](value, config)

  def toYamlStringOps[A: Type](value: Expr[A], config: Expr[YamlConfig]): Expr[String] =
    deriveInlineToYamlString[A](value, config)

  def derived[A: Type](config: Expr[YamlConfig]): Expr[KindlingsYamlEncoder[A]] = deriveEncoderTypeClass[A](config)
}
