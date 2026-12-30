package hearth.kindlings.scalacheckderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import org.scalacheck.Cogen

import scala.annotation.unused

@CrossMacroBundle
private[scalacheckderivation] trait CogenMacros extends ArbitraryMacrosImpl with CogenMacrosImpl {
  this: MacroCommons & StdExtensions & LoadStandardExtensionsOnce =>

  override protected def derivationPolicyTypeClassName: String = "Cogen"

  def deriveCogenEntry[A: Type]: Expr[Cogen[A]] = deriveCogen[A]

  def deriveCogenOnCompanion[A: Type](@unused companion: Expr[Cogen.type]): Expr[Cogen[A]] = deriveCogen[A]
}
