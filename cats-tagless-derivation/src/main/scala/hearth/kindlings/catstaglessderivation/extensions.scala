package hearth.kindlings.catstaglessderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.{
  ApplyKMacrosImpl,
  ContravariantKMacrosImpl,
  FunctorKMacrosImpl,
  InstrumentMacrosImpl,
  InvariantKMacrosImpl,
  SemigroupalKMacrosImpl
}

object KindlingsInvariantK {
  @CrossMacro
  def derived[Alg[_[_]]]: cats.tagless.InvariantK[Alg] =
    CrossMacroBundle[InvariantKMacrosImpl](_.deriveInvariantK[Alg])
}

object KindlingsFunctorK {
  @CrossMacro
  def derived[Alg[_[_]]]: cats.tagless.FunctorK[Alg] = CrossMacroBundle[FunctorKMacrosImpl](_.deriveFunctorK[Alg])
}

object KindlingsContravariantK {
  @CrossMacro
  def derived[Alg[_[_]]]: cats.tagless.ContravariantK[Alg] =
    CrossMacroBundle[ContravariantKMacrosImpl](_.deriveContravariantK[Alg])
}

object KindlingsSemigroupalK {
  @CrossMacro
  def derived[Alg[_[_]]]: cats.tagless.SemigroupalK[Alg] =
    CrossMacroBundle[SemigroupalKMacrosImpl](_.deriveSemigroupalK[Alg])
}

object KindlingsApplyK {
  @CrossMacro
  def derived[Alg[_[_]]]: cats.tagless.ApplyK[Alg] = CrossMacroBundle[ApplyKMacrosImpl](_.deriveApplyK[Alg])
}

object KindlingsInstrument {
  @CrossMacro
  def derived[Alg[_[_]]]: cats.tagless.aop.Instrument[Alg] =
    CrossMacroBundle[InstrumentMacrosImpl](_.deriveInstrument[Alg])
}
