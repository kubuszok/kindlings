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

@MacroAdapters
object KindlingsInvariantK {
  inline def derived[Alg[_[_]]]: cats.tagless.InvariantK[Alg] =
    MacroAdapters.forward[InvariantKMacros]("deriveInvariantK")
}

@MacroAdapters
object KindlingsFunctorK {
  inline def derived[Alg[_[_]]]: cats.tagless.FunctorK[Alg] = MacroAdapters.forward[FunctorKMacros]("deriveFunctorK")
}

@MacroAdapters
object KindlingsContravariantK {
  inline def derived[Alg[_[_]]]: cats.tagless.ContravariantK[Alg] =
    MacroAdapters.forward[ContravariantKMacros]("deriveContravariantK")
}

@MacroAdapters
object KindlingsSemigroupalK {
  inline def derived[Alg[_[_]]]: cats.tagless.SemigroupalK[Alg] =
    MacroAdapters.forward[SemigroupalKMacros]("deriveSemigroupalK")
}

@MacroAdapters
object KindlingsApplyK {
  inline def derived[Alg[_[_]]]: cats.tagless.ApplyK[Alg] = MacroAdapters.forward[ApplyKMacros]("deriveApplyK")
}

@MacroAdapters
object KindlingsInstrument {
  inline def derived[Alg[_[_]]]: cats.tagless.aop.Instrument[Alg] =
    MacroAdapters.forward[InstrumentMacros]("deriveInstrument")
}
