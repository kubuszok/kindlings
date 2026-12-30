package hearth.kindlings.catsderivation.internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.*

@CrossMacroBundle
trait BandMacrosImpl extends SemigroupMacrosImpl { this: MacroCommons & StdExtensions =>

  /** `cats.kernel.Band.derived`: an extension of the companion, whose value the derivation does not need. */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveBandViaCompanion[A: Type](companion: Expr[cats.kernel.Band.type]): Expr[cats.kernel.Band[A]] = deriveBand[A]

  @scala.annotation.nowarn("msg=is never used")
  def deriveBand[A: Type]: Expr[cats.kernel.Band[A]] = {
    val macroName = "Band.derived"
    implicit val BA: Type[cats.kernel.Band[A]] = BandTypes.Band[A]

    deriveSemigroupEntrypoint[A, cats.kernel.Band[A]](macroName) { doCombine =>
      Expr.quote {
        hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories.bandInstance[A] { (x: A, y: A) =>
          val _ = x
          val _ = y
          Expr.splice(doCombine(Expr.quote(x), Expr.quote(y)))
        }
      }
    }
  }

  protected object BandTypes {
    def Band: Type.Ctor1[cats.kernel.Band] =
      Type.Ctor1.of[cats.kernel.Band]
  }
}
