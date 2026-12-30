package hearth.kindlings.jsoniterderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacrosImpl
import com.github.plokhotnyuk.jsoniter_scala.core.JsonReaderException

private[jsoniterderivation] trait KindlingsJsonValueCodecCompanionCompat {
  this: KindlingsJsonValueCodec.type =>

  @CrossMacro
  implicit def derived[A](implicit config: JsoniterConfig): KindlingsJsonValueCodec[A] =
    CrossMacroBundle[CodecMacrosImpl](_.deriveCodecBound[A](config))

  @CrossMacro
  def writeToString[A](value: A)(implicit config: JsoniterConfig): String =
    CrossMacroBundle[CodecMacrosImpl](_.writeToStringBound[A](value)(config))

  @CrossMacro
  def readFromString[A](json: String)(implicit config: JsoniterConfig): Either[JsonReaderException, A] =
    CrossMacroBundle[CodecMacrosImpl](_.readFromStringBound[A](json)(config))
}
