package hearth.kindlings.xmlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacrosImpl

private[xmlderivation] trait KindlingsXmlCodecCompanionCompat { this: KindlingsXmlCodec.type =>

  @CrossMacro
  implicit def derived[A](implicit config: XmlConfig): KindlingsXmlCodec[A] =
    CrossMacroBundle[CodecMacrosImpl](_.deriveCodecTypeClass[A](config))
}
