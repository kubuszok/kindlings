package hearth.kindlings.xmlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.EncoderMacrosImpl

private[xmlderivation] trait KindlingsXmlEncoderCompanionCompat { this: KindlingsXmlEncoder.type =>

  @CrossMacro
  def encode[A](value: A, elementName: String)(implicit config: XmlConfig): scala.xml.Elem =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveInlineEncode[A](value, elementName)(config))

  @CrossMacro
  def toXmlString[A](value: A, elementName: String)(implicit config: XmlConfig): String =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveInlineToXmlString[A](value, elementName)(config))

  @CrossMacro
  implicit def derived[A](implicit config: XmlConfig): KindlingsXmlEncoder[A] =
    CrossMacroBundle[EncoderMacrosImpl](_.deriveEncoderTypeClass[A](config))
}
