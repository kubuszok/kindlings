package hearth.kindlings.jsoniterderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacros
import com.github.plokhotnyuk.jsoniter_scala.core.JsonKeyCodec

private[jsoniterderivation] trait KindlingsJsonCodecCompanionCompat extends KindlingsJsonCodecCompanionPlatform {
  this: KindlingsJsonCodec.type =>

  @CrossMacro
  def deriveKeyCodec[A](implicit config: JsoniterConfig): JsonKeyCodec[A] =
    CrossMacroBundle[CodecMacros](_.deriveKeyCodec[A](config))
}
