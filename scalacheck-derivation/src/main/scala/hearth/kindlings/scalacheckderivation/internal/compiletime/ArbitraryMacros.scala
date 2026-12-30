package hearth.kindlings.scalacheckderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import org.scalacheck.Arbitrary

import scala.annotation.unused

@CrossMacroBundle
private[scalacheckderivation] trait ArbitraryMacros extends ArbitraryMacrosImpl with CogenMacrosImpl {
  this: MacroCommons & StdExtensions & LoadStandardExtensionsOnce =>

  override protected def derivationPolicyTypeClassName: String = "Arbitrary"

  def deriveArbitraryEntry[A: Type]: Expr[Arbitrary[A]] = deriveArbitrary[A]

  def deriveArbitraryOnCompanion[A: Type](@unused companion: Expr[Arbitrary.type]): Expr[Arbitrary[A]] =
    deriveArbitrary[A]
}
