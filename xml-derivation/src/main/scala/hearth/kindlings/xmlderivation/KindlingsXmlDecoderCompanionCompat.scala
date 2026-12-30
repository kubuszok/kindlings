package hearth.kindlings.xmlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.DecoderMacros

private[xmlderivation] trait KindlingsXmlDecoderCompanionCompat { this: KindlingsXmlDecoder.type =>

  @CrossMacro
  def decode[A](elem: scala.xml.Elem)(implicit config: XmlConfig): Either[XmlDecodingError, A] =
    CrossMacroBundle[DecoderMacros](_.decode[A](elem)(config))

  @CrossMacro
  def fromXmlString[A](xml: String)(implicit config: XmlConfig): Either[XmlDecodingError, A] =
    CrossMacroBundle[DecoderMacros](_.fromXmlString[A](xml)(config))

  @CrossMacro
  implicit def derived[A](implicit config: XmlConfig): KindlingsXmlDecoder[A] =
    CrossMacroBundle[DecoderMacros](_.derived[A](config))
}
