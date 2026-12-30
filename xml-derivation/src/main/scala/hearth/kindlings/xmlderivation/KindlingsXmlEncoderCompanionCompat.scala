package hearth.kindlings.xmlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.EncoderMacros

private[xmlderivation] trait KindlingsXmlEncoderCompanionCompat { this: KindlingsXmlEncoder.type =>

  @CrossMacro
  def encode[A](value: A, elementName: String)(implicit config: XmlConfig): scala.xml.Elem =
    CrossMacroBundle[EncoderMacros](_.encode[A](value, elementName)(config))

  @CrossMacro
  def toXmlString[A](value: A, elementName: String)(implicit config: XmlConfig): String =
    CrossMacroBundle[EncoderMacros](_.toXmlString[A](value, elementName)(config))

  @CrossMacro
  implicit def derived[A](implicit config: XmlConfig): KindlingsXmlEncoder[A] =
    CrossMacroBundle[EncoderMacros](_.derived[A](config))
}
