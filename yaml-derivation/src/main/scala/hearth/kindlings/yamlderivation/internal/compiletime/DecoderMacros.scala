package hearth.kindlings.yamlderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.yamlderivation.{KindlingsYamlDecoder, YamlConfig}
import hearth.std.StdExtensions
import org.virtuslab.yaml.{ConstructError, Node, YamlError}

/** Entry points of the decoder macros, apart from [[DecoderMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[yamlderivation] trait DecoderMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & LoadStandardExtensionsOnce & DecoderMacrosImpl =>

  def decode[A: Type](node: Expr[Node])(config: Expr[YamlConfig]): Expr[Either[ConstructError, A]] =
    deriveInlineDecode[A](node, config)

  def fromYamlString[A: Type](yaml: Expr[String])(config: Expr[YamlConfig]): Expr[Either[YamlError, A]] =
    deriveInlineFromYamlString[A](yaml, config)

  def fromYamlStringOps[A: Type](yaml: Expr[String], config: Expr[YamlConfig]): Expr[Either[YamlError, A]] =
    deriveInlineFromYamlString[A](yaml, config)

  def derived[A: Type](config: Expr[YamlConfig]): Expr[KindlingsYamlDecoder[A]] = deriveDecoderTypeClass[A](config)
}
