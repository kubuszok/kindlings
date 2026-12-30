package hearth.kindlings.yamlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.DecoderMacros
import org.virtuslab.yaml.{ConstructError, Node, YamlError}

private[yamlderivation] trait KindlingsYamlDecoderCompanionCompat { this: KindlingsYamlDecoder.type =>

  @CrossMacro
  def decode[A](node: Node)(implicit config: YamlConfig): Either[ConstructError, A] =
    CrossMacroBundle[DecoderMacros](_.decode[A](node)(config))

  @CrossMacro
  def fromYamlString[A](yaml: String)(implicit config: YamlConfig): Either[YamlError, A] =
    CrossMacroBundle[DecoderMacros](_.fromYamlString[A](yaml)(config))

  @CrossMacro
  implicit def derived[A](implicit config: YamlConfig): KindlingsYamlDecoder[A] =
    CrossMacroBundle[DecoderMacros](_.derived[A](config))
}
