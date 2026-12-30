package hearth.kindlings.xmlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.{DecoderMacrosImpl, EncoderMacrosImpl}

object syntax {

  implicit class XmlWriteOps[A](private val value: A) extends AnyVal {
    @CrossMacro
    def toXmlString(elementName: String)(implicit config: XmlConfig): String =
      CrossMacroBundle[EncoderMacrosImpl](_.deriveInlineToXmlString[A](value, elementName)(config))
  }

  implicit class XmlReadOps(private val xml: String) extends AnyVal {
    @CrossMacro
    def fromXmlString[A](implicit config: XmlConfig): Either[XmlDecodingError, A] =
      CrossMacroBundle[DecoderMacrosImpl](_.deriveInlineFromXmlStringOps[A](xml, config))
  }
}
