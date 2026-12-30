package hearth.kindlings.yamlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacros

private[yamlderivation] trait KindlingsYamlCodecCompanionCompat { this: KindlingsYamlCodec.type =>

  @CrossMacro
  implicit def derived[A](implicit config: YamlConfig): KindlingsYamlCodec[A] =
    CrossMacroBundle[CodecMacros](_.derived[A](config))
}
