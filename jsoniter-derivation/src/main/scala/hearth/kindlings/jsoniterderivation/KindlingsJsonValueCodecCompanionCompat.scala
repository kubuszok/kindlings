package hearth.kindlings.jsoniterderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacros
import com.github.plokhotnyuk.jsoniter_scala.core.JsonReaderException

private[jsoniterderivation] trait KindlingsJsonValueCodecCompanionCompat {
  this: KindlingsJsonValueCodec.type =>

  @CrossMacro
  implicit def derived[A](implicit config: JsoniterConfig): KindlingsJsonValueCodec[A] =
    CrossMacroBundle[CodecMacros](_.derived[A](config))

  @CrossMacro
  def writeToString[A](value: A)(implicit config: JsoniterConfig): String =
    CrossMacroBundle[CodecMacros](_.writeToString[A](value)(config))

  @CrossMacro
  def readFromString[A](json: String)(implicit config: JsoniterConfig): Either[JsonReaderException, A] =
    CrossMacroBundle[CodecMacros](_.readFromString[A](json)(config))
}
