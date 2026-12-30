package hearth.kindlings.jsoniterderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacrosImpl
import com.github.plokhotnyuk.jsoniter_scala.core.JsonReaderException

object syntax {

  implicit class JsoniterWriteOps[A](private val value: A) extends AnyVal {
    @CrossMacro
    def toJsonString(implicit config: JsoniterConfig): String =
      CrossMacroBundle[CodecMacrosImpl](_.writeToStringBoundOps[A](value, config))
  }

  implicit class JsoniterReadOps(private val json: String) extends AnyVal {
    @CrossMacro
    def fromJsonString[A](implicit config: JsoniterConfig): Either[JsonReaderException, A] =
      CrossMacroBundle[CodecMacrosImpl](_.readFromStringBoundOps[A](json, config))
  }
}
