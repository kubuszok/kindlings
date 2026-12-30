package hearth.kindlings.jsoniterderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacros
import com.github.plokhotnyuk.jsoniter_scala.core.JsonReaderException

object syntax {

  implicit class JsoniterWriteOps[A](private val value: A) extends AnyVal {
    @CrossMacro
    def toJsonString(implicit config: JsoniterConfig): String =
      CrossMacroBundle[CodecMacros](_.toJsonString[A](value, config))
  }

  implicit class JsoniterReadOps(private val json: String) extends AnyVal {
    @CrossMacro
    def fromJsonString[A](implicit config: JsoniterConfig): Either[JsonReaderException, A] =
      CrossMacroBundle[CodecMacros](_.fromJsonString[A](json, config))
  }
}
