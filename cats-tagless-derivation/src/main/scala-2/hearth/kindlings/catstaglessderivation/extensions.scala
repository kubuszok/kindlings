package hearth.kindlings.catstaglessderivation

import hearth.MacroAdapters
import internal.compiletime.{
  ApplyKMacros,
  ContravariantKMacros,
  FunctorKMacros,
  InstrumentMacros,
  InvariantKMacros,
  SemigroupalKMacros
}

import scala.language.experimental.macros

@MacroAdapters
object KindlingsInvariantK {
  def derived[Alg[_[_]]]: cats.tagless.InvariantK[Alg] = MacroAdapters.forward[InvariantKMacros]("deriveInvariantK")
}

@MacroAdapters
object KindlingsFunctorK {
  def derived[Alg[_[_]]]: cats.tagless.FunctorK[Alg] = MacroAdapters.forward[FunctorKMacros]("deriveFunctorK")
}

@MacroAdapters
object KindlingsContravariantK {
  def derived[Alg[_[_]]]: cats.tagless.ContravariantK[Alg] =
    MacroAdapters.forward[ContravariantKMacros]("deriveContravariantK")
}

@MacroAdapters
object KindlingsSemigroupalK {
  def derived[Alg[_[_]]]: cats.tagless.SemigroupalK[Alg] =
    MacroAdapters.forward[SemigroupalKMacros]("deriveSemigroupalK")
}

@MacroAdapters
object KindlingsApplyK {
  def derived[Alg[_[_]]]: cats.tagless.ApplyK[Alg] = MacroAdapters.forward[ApplyKMacros]("deriveApplyK")
}

@MacroAdapters
object KindlingsInstrument {
  def derived[Alg[_[_]]]: cats.tagless.aop.Instrument[Alg] = MacroAdapters.forward[InstrumentMacros]("deriveInstrument")
}
