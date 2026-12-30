package hearth.kindlings.xmlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.DecoderMacrosImpl

private[xmlderivation] trait KindlingsXmlDecoderCompanionCompat { this: KindlingsXmlDecoder.type =>

  @CrossMacro
  def decode[A](elem: scala.xml.Elem)(implicit config: XmlConfig): Either[XmlDecodingError, A] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveInlineDecode[A](elem)(config))

  @CrossMacro
  def fromXmlString[A](xml: String)(implicit config: XmlConfig): Either[XmlDecodingError, A] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveInlineFromXmlString[A](xml)(config))

  @CrossMacro
  implicit def derived[A](implicit config: XmlConfig): KindlingsXmlDecoder[A] =
    CrossMacroBundle[DecoderMacrosImpl](_.deriveDecoderTypeClass[A](config))
}
