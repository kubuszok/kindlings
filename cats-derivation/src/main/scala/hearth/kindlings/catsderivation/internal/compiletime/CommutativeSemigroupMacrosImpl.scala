package hearth.kindlings.catsderivation.internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.*

/** CommutativeSemigroup derivation: delegates to Semigroup derivation and wraps in CommutativeSemigroup. */
@CrossMacroBundle
trait CommutativeSemigroupMacrosImpl extends SemigroupMacrosImpl { this: MacroCommons & StdExtensions =>

  /** `cats.kernel.CommutativeSemigroup.derived`: an extension of the companion, whose value the derivation does not
    * need.
    */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveCommutativeSemigroupViaCompanion[A: Type](
      companion: Expr[cats.kernel.CommutativeSemigroup.type]
  ): Expr[cats.kernel.CommutativeSemigroup[A]] = deriveCommutativeSemigroup[A]

  @scala.annotation.nowarn("msg=is never used")
  def deriveCommutativeSemigroup[A: Type]: Expr[cats.kernel.CommutativeSemigroup[A]] = {
    val macroName = "CommutativeSemigroup.derived"
    implicit val CSA: Type[cats.kernel.CommutativeSemigroup[A]] = CommutativeSemigroupTypes.CommutativeSemigroup[A]

    deriveSemigroupEntrypoint[A, cats.kernel.CommutativeSemigroup[A]](macroName) { doCombine =>
      Expr.quote {
        hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories.commutativeSemigroupInstance[A] {
          (x: A, y: A) =>
            val _ = x
            val _ = y
            Expr.splice(doCombine(Expr.quote(x), Expr.quote(y)))
        }
      }
    }
  }

  protected object CommutativeSemigroupTypes {
    def CommutativeSemigroup: Type.Ctor1[cats.kernel.CommutativeSemigroup] =
      Type.Ctor1.of[cats.kernel.CommutativeSemigroup]
  }
}
