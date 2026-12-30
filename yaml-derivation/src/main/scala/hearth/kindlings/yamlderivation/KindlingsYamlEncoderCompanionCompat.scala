package hearth.kindlings.yamlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.EncoderMacros
import org.virtuslab.yaml.Node

private[yamlderivation] trait KindlingsYamlEncoderCompanionCompat { this: KindlingsYamlEncoder.type =>

  @CrossMacro
  def encode[A](value: A)(implicit config: YamlConfig): Node =
    CrossMacroBundle[EncoderMacros](_.encode[A](value)(config))

  @CrossMacro
  def toYamlString[A](value: A)(implicit config: YamlConfig): String =
    CrossMacroBundle[EncoderMacros](_.toYamlString[A](value)(config))

  @CrossMacro
  implicit def derived[A](implicit config: YamlConfig): KindlingsYamlEncoder[A] =
    CrossMacroBundle[EncoderMacros](_.derived[A](config))
}
