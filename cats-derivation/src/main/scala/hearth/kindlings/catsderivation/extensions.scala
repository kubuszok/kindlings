package hearth.kindlings.catsderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.*

// The name is Scala 2's: the implicit classes are nested in this trait in the released Scala 2 artifacts.
trait CatsDerivationScala2Extensions {

  implicit class ShowDerived(private val companion: cats.Show.type) {
    @CrossMacro
    def derived[A]: cats.Show[A] = CrossMacroBundle[ShowMacrosImpl](_.deriveShowViaCompanion[A](companion))
  }

  implicit class ShowPrettyDerived(private val companion: ShowPretty.type) {
    @CrossMacro
    def derived[A]: ShowPretty[A] = CrossMacroBundle[ShowPrettyMacrosImpl](_.deriveShowPrettyViaCompanion[A](companion))
  }

  implicit class EqDerived(private val companion: cats.kernel.Eq.type) {
    @CrossMacro
    def derived[A]: cats.kernel.Eq[A] = CrossMacroBundle[EqMacrosImpl](_.deriveEqViaCompanion[A](companion))
  }

  implicit class OrderDerived(private val companion: cats.kernel.Order.type) {
    @CrossMacro
    def derived[A]: cats.kernel.Order[A] = CrossMacroBundle[OrderMacrosImpl](_.deriveOrderViaCompanion[A](companion))
  }

  implicit class PartialOrderDerived(private val companion: cats.kernel.PartialOrder.type) {
    @CrossMacro
    def derived[A]: cats.kernel.PartialOrder[A] =
      CrossMacroBundle[PartialOrderMacrosImpl](_.derivePartialOrderViaCompanion[A](companion))
  }

  implicit class HashDerived(private val companion: cats.kernel.Hash.type) {
    @CrossMacro
    def derived[A]: cats.kernel.Hash[A] = CrossMacroBundle[HashMacrosImpl](_.deriveHashViaCompanion[A](companion))
  }

  implicit class SemigroupDerived(private val companion: cats.kernel.Semigroup.type) {
    @CrossMacro
    def derived[A]: cats.kernel.Semigroup[A] =
      CrossMacroBundle[SemigroupMacrosImpl](_.deriveSemigroupViaCompanion[A](companion))
  }

  implicit class MonoidDerived(private val companion: cats.kernel.Monoid.type) {
    @CrossMacro
    def derived[A]: cats.kernel.Monoid[A] = CrossMacroBundle[MonoidMacrosImpl](_.deriveMonoidViaCompanion[A](companion))
  }

  implicit class CommutativeSemigroupDerived(private val companion: cats.kernel.CommutativeSemigroup.type) {
    @CrossMacro
    def derived[A]: cats.kernel.CommutativeSemigroup[A] =
      CrossMacroBundle[CommutativeSemigroupMacrosImpl](_.deriveCommutativeSemigroupViaCompanion[A](companion))
  }

  implicit class CommutativeMonoidDerived(private val companion: cats.kernel.CommutativeMonoid.type) {
    @CrossMacro
    def derived[A]: cats.kernel.CommutativeMonoid[A] =
      CrossMacroBundle[CommutativeMonoidMacrosImpl](_.deriveCommutativeMonoidViaCompanion[A](companion))
  }

  implicit class BandDerived(private val companion: cats.kernel.Band.type) {
    @CrossMacro
    def derived[A]: cats.kernel.Band[A] = CrossMacroBundle[BandMacrosImpl](_.deriveBandViaCompanion[A](companion))
  }

  implicit class SemilatticeDerived(private val companion: cats.kernel.Semilattice.type) {
    @CrossMacro
    def derived[A]: cats.kernel.Semilattice[A] =
      CrossMacroBundle[SemilatticeMacrosImpl](_.deriveSemilatticeViaCompanion[A](companion))
  }

  implicit class BoundedSemilatticeDerived(private val companion: cats.kernel.BoundedSemilattice.type) {
    @CrossMacro
    def derived[A]: cats.kernel.BoundedSemilattice[A] =
      CrossMacroBundle[BoundedSemilatticeMacrosImpl](_.deriveBoundedSemilatticeViaCompanion[A](companion))
  }

  implicit class GroupDerived(private val companion: cats.kernel.Group.type) {
    @CrossMacro
    def derived[A]: cats.kernel.Group[A] = CrossMacroBundle[GroupMacrosImpl](_.deriveGroupViaCompanion[A](companion))
  }

  implicit class CommutativeGroupDerived(private val companion: cats.kernel.CommutativeGroup.type) {
    @CrossMacro
    def derived[A]: cats.kernel.CommutativeGroup[A] =
      CrossMacroBundle[CommutativeGroupMacrosImpl](_.deriveCommutativeGroupViaCompanion[A](companion))
  }

  implicit class EmptyDerived(private val companion: alleycats.Empty.type) {
    @CrossMacro
    def derived[A]: alleycats.Empty[A] = CrossMacroBundle[EmptyMacrosImpl](_.deriveEmptyViaCompanion[A](companion))
  }

  implicit class FunctorDerived(private val companion: cats.Functor.type) {
    @CrossMacro
    def derived[F[_]]: cats.Functor[F] = CrossMacroBundle[FunctorMacrosImpl](_.deriveFunctorViaCompanion[F](companion))
  }

  implicit class ContravariantDerived(private val companion: cats.Contravariant.type) {
    @CrossMacro
    def derived[F[_]]: cats.Contravariant[F] =
      CrossMacroBundle[ContravariantMacrosImpl](_.deriveContravariantViaCompanion[F](companion))
  }

  implicit class InvariantDerived(private val companion: cats.Invariant.type) {
    @CrossMacro
    def derived[F[_]]: cats.Invariant[F] =
      CrossMacroBundle[InvariantMacrosImpl](_.deriveInvariantViaCompanion[F](companion))
  }

  implicit class PureDerived(private val companion: alleycats.Pure.type) {
    @CrossMacro
    def derived[F[_]]: alleycats.Pure[F] = CrossMacroBundle[PureMacrosImpl](_.derivePureViaCompanion[F](companion))
  }

  implicit class EmptyKDerived(private val companion: alleycats.EmptyK.type) {
    @CrossMacro
    def derived[F[_]]: alleycats.EmptyK[F] =
      CrossMacroBundle[EmptyKMacrosImpl](_.deriveEmptyKViaCompanion[F](companion))
  }

  implicit class SemigroupKDerived(private val companion: cats.SemigroupK.type) {
    @CrossMacro
    def derived[F[_]]: cats.SemigroupK[F] =
      CrossMacroBundle[SemigroupKMacrosImpl](_.deriveSemigroupKViaCompanion[F](companion))
  }

  implicit class MonoidKDerived(private val companion: cats.MonoidK.type) {
    @CrossMacro
    def derived[F[_]]: cats.MonoidK[F] = CrossMacroBundle[MonoidKMacrosImpl](_.deriveMonoidKViaCompanion[F](companion))
  }

  implicit class ApplyDerived(private val companion: cats.Apply.type) {
    @CrossMacro
    def derived[F[_]]: cats.Apply[F] = CrossMacroBundle[ApplyMacrosImpl](_.deriveApplyViaCompanion[F](companion))
  }

  implicit class ApplicativeDerived(private val companion: cats.Applicative.type) {
    @CrossMacro
    def derived[F[_]]: cats.Applicative[F] =
      CrossMacroBundle[ApplicativeMacrosImpl](_.deriveApplicativeViaCompanion[F](companion))
  }

  implicit class FoldableDerived(private val companion: cats.Foldable.type) {
    @CrossMacro
    def derived[F[_]]: cats.Foldable[F] =
      CrossMacroBundle[FoldableMacrosImpl](_.deriveFoldableViaCompanion[F](companion))
  }

  implicit class TraverseDerived(private val companion: cats.Traverse.type) {
    @CrossMacro
    def derived[F[_]]: cats.Traverse[F] =
      CrossMacroBundle[TraverseMacrosImpl](_.deriveTraverseViaCompanion[F](companion))
  }

  implicit class ReducibleDerived(private val companion: cats.Reducible.type) {
    @CrossMacro
    def derived[F[_]]: cats.Reducible[F] =
      CrossMacroBundle[ReducibleMacrosImpl](_.deriveReducibleViaCompanion[F](companion))
  }

  implicit class NonEmptyTraverseDerived(private val companion: cats.NonEmptyTraverse.type) {
    @CrossMacro
    def derived[F[_]]: cats.NonEmptyTraverse[F] =
      CrossMacroBundle[NonEmptyTraverseMacrosImpl](_.deriveNonEmptyTraverseViaCompanion[F](companion))
  }

  implicit class NonEmptyAlternativeDerived(private val companion: cats.NonEmptyAlternative.type) {
    @CrossMacro
    def derived[F[_]]: cats.NonEmptyAlternative[F] =
      CrossMacroBundle[NonEmptyAlternativeMacrosImpl](_.deriveNonEmptyAlternativeViaCompanion[F](companion))
  }

  implicit class AlternativeDerived(private val companion: cats.Alternative.type) {
    @CrossMacro
    def derived[F[_]]: cats.Alternative[F] =
      CrossMacroBundle[AlternativeMacrosImpl](_.deriveAlternativeViaCompanion[F](companion))
  }

  implicit class ConsKDerived(private val companion: alleycats.ConsK.type) {
    @CrossMacro
    def derived[F[_]]: alleycats.ConsK[F] = CrossMacroBundle[ConsKMacrosImpl](_.deriveConsKViaCompanion[F](companion))
  }

  implicit class BifunctorDerived(private val companion: cats.Bifunctor.type) {
    @CrossMacro
    def derived[F[_, _]]: cats.Bifunctor[F] =
      CrossMacroBundle[BifunctorMacrosImpl](_.deriveBifunctorViaCompanion[F](companion))
  }

  implicit class BifoldableDerived(private val companion: cats.Bifoldable.type) {
    @CrossMacro
    def derived[F[_, _]]: cats.Bifoldable[F] =
      CrossMacroBundle[BifoldableMacrosImpl](_.deriveBifoldableViaCompanion[F](companion))
  }

  implicit class BitraverseDerived(private val companion: cats.Bitraverse.type) {
    @CrossMacro
    def derived[F[_, _]]: cats.Bitraverse[F] =
      CrossMacroBundle[BitraverseMacrosImpl](_.deriveBitraverseViaCompanion[F](companion))
  }
}

object extensions extends CatsDerivationScala2Extensions
