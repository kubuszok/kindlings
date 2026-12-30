package hearth.kindlings.circederivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CodecMacrosImpl

private[circederivation] trait KindlingsCodecAsObjectCompanionCompat { this: KindlingsCodecAsObject.type =>

  @CrossMacro
  implicit def derived[A](implicit config: Configuration): KindlingsCodecAsObject[A] =
    CrossMacroBundle[CodecMacrosImpl](_.deriveCodecAsObjectTypeClass[A](config))
}
