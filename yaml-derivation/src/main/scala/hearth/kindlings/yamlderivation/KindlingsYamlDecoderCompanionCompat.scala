package hearth.kindlings.yamlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.DecoderMacrosImpl
import org.virtuslab.yaml.{ConstructError, Node, YamlError}

private[yamlderivation] trait KindlingsYamlDecoderCompanionCompat { this: KindlingsYamlDecoder.type =>

  @CrossMacro
  def decode[A](node: Node)(implicit config: YamlConfig): Either[ConstructError, A] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveInlineDecode[A](node)(config))

  @CrossMacro
  def fromYamlString[A](yaml: String)(implicit config: YamlConfig): Either[YamlError, A] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveInlineFromYamlString[A](yaml)(config))

  @CrossMacro
  implicit def derived[A](implicit config: YamlConfig): KindlingsYamlDecoder[A] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveDecoderTypeClass[A](config))
}
