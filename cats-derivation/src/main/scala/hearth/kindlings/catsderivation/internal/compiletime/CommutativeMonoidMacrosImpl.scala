package hearth.kindlings.catsderivation.internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.*

/** CommutativeMonoid derivation: delegates to Monoid derivation and wraps in CommutativeMonoid. */
@CrossMacroBundle
trait CommutativeMonoidMacrosImpl extends MonoidMacrosImpl { this: MacroCommons & StdExtensions =>

  /** `cats.kernel.CommutativeMonoid.derived`: an extension of the companion, whose value the derivation does not need.
    */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveCommutativeMonoidViaCompanion[A: Type](
      companion: Expr[cats.kernel.CommutativeMonoid.type]
  ): Expr[cats.kernel.CommutativeMonoid[A]] = deriveCommutativeMonoid[A]

  @scala.annotation.nowarn("msg=is never used")
  def deriveCommutativeMonoid[A: Type]: Expr[cats.kernel.CommutativeMonoid[A]] = {
    val macroName = "CommutativeMonoid.derived"
    implicit val CMA: Type[cats.kernel.CommutativeMonoid[A]] = CommutativeMonoidTypes.CommutativeMonoid[A]

    deriveMonoidEntrypoint[A, cats.kernel.CommutativeMonoid[A]](macroName) { (doEmpty, doCombine) =>
      Expr.quote {
        hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories.commutativeMonoidInstance[A](
          Expr.splice(doEmpty),
          (x: A, y: A) => {
            val _ = x
            val _ = y
            Expr.splice(doCombine(Expr.quote(x), Expr.quote(y)))
          }
        )
      }
    }
  }

  protected object CommutativeMonoidTypes {
    def CommutativeMonoid: Type.Ctor1[cats.kernel.CommutativeMonoid] =
      Type.Ctor1.of[cats.kernel.CommutativeMonoid]
  }
}
