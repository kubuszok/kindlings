package hearth.kindlings.pureconfigderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.WriterMacrosImpl

private[pureconfigderivation] trait KindlingsConfigWriterCompanionCompat { this: KindlingsConfigWriter.type =>

  @CrossMacro
  implicit def derived[A](implicit config: PureConfig): KindlingsConfigWriter[A] =
    CrossMacroBundle[WriterMacrosImpl](_.deriveWriterTypeClass[A](config))
}
