package hearth.kindlings.xmlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacros

private[xmlderivation] trait KindlingsXmlCodecCompanionCompat { this: KindlingsXmlCodec.type =>

  @CrossMacro
  implicit def derived[A](implicit config: XmlConfig): KindlingsXmlCodec[A] =
    CrossMacroBundle[CodecMacros](_.derived[A](config))
}
