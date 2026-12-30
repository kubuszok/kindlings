package hearth.kindlings.sconfigderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.ReaderMacrosImpl

private[sconfigderivation] trait ConfigReaderCompanionCompat { this: ConfigReader.type =>

  // Note: not implicit on Scala 2 to avoid clashing with the built-in instances
  // (intReader, stringReader, etc.). Users summon a derived instance explicitly via
  // `ConfigReader.derived[Foo]` and assign it to an implicit val, or use `derives`
  // syntax on Scala 3.
  @CrossMacro
  def derived[A](implicit config: SConfig): ConfigReader[A] =
    CrossMacroBundle[ReaderMacrosImpl](_.deriveReaderTypeClass[A](config))
}
