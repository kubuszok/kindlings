package hearth.kindlings.yamlderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.{DecoderMacros, EncoderMacros}
import org.virtuslab.yaml.YamlError

object syntax {

  implicit class YamlWriteOps[A](private val value: A) extends AnyVal {
    @CrossMacro
    def toYamlString(implicit config: YamlConfig): String =
      CrossMacroBundle[EncoderMacros](_.toYamlStringOps[A](value, config))
  }

  implicit class YamlReadOps(private val yaml: String) extends AnyVal {
    @CrossMacro
    def fromYamlString[A](implicit config: YamlConfig): Either[YamlError, A] =
      CrossMacroBundle[DecoderMacros](_.fromYamlStringOps[A](yaml, config))
  }
}
