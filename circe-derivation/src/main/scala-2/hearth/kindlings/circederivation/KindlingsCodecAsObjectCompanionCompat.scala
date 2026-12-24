package hearth.kindlings.circederivation

import hearth.MacroAdapters
import internal.compiletime.CodecMacros
import scala.language.experimental.macros

@MacroAdapters
private[circederivation] trait KindlingsCodecAsObjectCompanionCompat { this: KindlingsCodecAsObject.type =>

  implicit def derived[A](implicit config: Configuration): KindlingsCodecAsObject[A] =
    MacroAdapters.forward[CodecMacros]("deriveCodecAsObjectTypeClass")
}
