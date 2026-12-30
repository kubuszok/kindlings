package hearth.kindlings.circederivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacros

private[circederivation] trait KindlingsCodecAsObjectCompanionCompat { this: KindlingsCodecAsObject.type =>

  @CrossMacro
  implicit def derived[A](implicit config: Configuration): KindlingsCodecAsObject[A] =
    CrossMacroBundle[CodecMacros](_.derived[A](config))
}
