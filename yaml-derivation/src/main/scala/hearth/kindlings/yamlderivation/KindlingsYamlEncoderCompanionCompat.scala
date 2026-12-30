package hearth.kindlings.yamlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.EncoderMacrosImpl
import org.virtuslab.yaml.Node

private[yamlderivation] trait KindlingsYamlEncoderCompanionCompat { this: KindlingsYamlEncoder.type =>

  @CrossMacro
  def encode[A](value: A)(implicit config: YamlConfig): Node =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveInlineEncode[A](value)(config))

  @CrossMacro
  def toYamlString[A](value: A)(implicit config: YamlConfig): String =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveInlineToYamlString[A](value)(config))

  @CrossMacro
  implicit def derived[A](implicit config: YamlConfig): KindlingsYamlEncoder[A] =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveEncoderTypeClass[A](config))
}
