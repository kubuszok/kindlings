package hearth.kindlings.catsderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.*

object auto {

  object show {
    @CrossMacro
    implicit def deriveShow[A]: cats.Show[A] = CrossMacroBundle[ShowMacrosImpl](_.deriveShow[A])
  }

  object eq {
    @CrossMacro
    implicit def deriveEq[A]: cats.kernel.Eq[A] = CrossMacroBundle[EqMacrosImpl](_.deriveEq[A])
  }

  object order {
    @CrossMacro
    implicit def deriveOrder[A]: cats.kernel.Order[A] = CrossMacroBundle[OrderMacrosImpl](_.deriveOrder[A])
  }

  object partialOrder {
    @CrossMacro
    implicit def derivePartialOrder[A]: cats.kernel.PartialOrder[A] =
      CrossMacroBundle[PartialOrderMacrosImpl](_.derivePartialOrder[A])
  }

  object hash {
    @CrossMacro
    implicit def deriveHash[A]: cats.kernel.Hash[A] = CrossMacroBundle[HashMacrosImpl](_.deriveHash[A])
  }

  object semigroup {
    @CrossMacro
    implicit def deriveSemigroup[A]: cats.kernel.Semigroup[A] =
      CrossMacroBundle[SemigroupMacrosImpl](_.deriveSemigroup[A])
  }

  object monoid {
    @CrossMacro
    implicit def deriveMonoid[A]: cats.kernel.Monoid[A] = CrossMacroBundle[MonoidMacrosImpl](_.deriveMonoid[A])
  }

  object empty {
    @CrossMacro
    implicit def deriveEmpty[A]: alleycats.Empty[A] = CrossMacroBundle[EmptyMacrosImpl](_.deriveEmpty[A])
  }
}
