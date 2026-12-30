package hearth.kindlings.yamlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacrosImpl

private[yamlderivation] trait KindlingsYamlCodecCompanionCompat { this: KindlingsYamlCodec.type =>

  @CrossMacro
  implicit def derived[A](implicit config: YamlConfig): KindlingsYamlCodec[A] =
    CrossMacroBundle[CodecMacrosImpl](_.deriveCodecTypeClass[A](config))
}
