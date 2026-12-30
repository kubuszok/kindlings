package hearth.kindlings.xmlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.{DecoderMacros, EncoderMacros}

object syntax {

  implicit class XmlWriteOps[A](private val value: A) extends AnyVal {
    @CrossMacro
    def toXmlString(elementName: String)(implicit config: XmlConfig): String =
      CrossMacroBundle[EncoderMacros](_.toXmlString[A](value, elementName)(config))
  }

  implicit class XmlReadOps(private val xml: String) extends AnyVal {
    @CrossMacro
    def fromXmlString[A](implicit config: XmlConfig): Either[XmlDecodingError, A] =
      CrossMacroBundle[DecoderMacros](_.fromXmlStringOps[A](xml, config))
  }
}
