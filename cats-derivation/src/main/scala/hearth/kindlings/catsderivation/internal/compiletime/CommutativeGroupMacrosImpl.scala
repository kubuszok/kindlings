package hearth.kindlings.catsderivation.internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.*

@CrossMacroBundle
trait CommutativeGroupMacrosImpl extends GroupMacrosImpl { this: MacroCommons & StdExtensions =>

  /** `cats.kernel.CommutativeGroup.derived`: an extension of the companion, whose value the derivation does not need.
    */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveCommutativeGroupViaCompanion[A: Type](
      companion: Expr[cats.kernel.CommutativeGroup.type]
  ): Expr[cats.kernel.CommutativeGroup[A]] = deriveCommutativeGroup[A]

  @scala.annotation.nowarn("msg=is never used")
  def deriveCommutativeGroup[A: Type]: Expr[cats.kernel.CommutativeGroup[A]] = {
    val macroName = "CommutativeGroup.derived"
    implicit val CGA: Type[cats.kernel.CommutativeGroup[A]] = CommutativeGroupTypes.CommutativeGroup[A]

    deriveGroupEntrypoint[A, cats.kernel.CommutativeGroup[A]](macroName) { (doEmpty, doCombine, doInverse) =>
      Expr.quote {
        hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories.commutativeGroupInstance[A](
          Expr.splice(doEmpty),
          (x: A, y: A) => {
            val _ = x
            val _ = y
            Expr.splice(doCombine(Expr.quote(x), Expr.quote(y)))
          },
          (a: A) => {
            val _ = a
            Expr.splice(doInverse(Expr.quote(a)))
          }
        )
      }
    }
  }

  protected object CommutativeGroupTypes {
    def CommutativeGroup: Type.Ctor1[cats.kernel.CommutativeGroup] =
      Type.Ctor1.of[cats.kernel.CommutativeGroup]
  }
}
