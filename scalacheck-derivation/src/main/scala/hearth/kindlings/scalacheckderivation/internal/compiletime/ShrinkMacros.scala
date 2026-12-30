package hearth.kindlings.scalacheckderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions
import org.scalacheck.Shrink

import scala.annotation.unused

@CrossMacroBundle
private[scalacheckderivation] trait ShrinkMacros extends ShrinkMacrosImpl {
  this: MacroCommons & StdExtensions & LoadStandardExtensionsOnce =>

  def deriveShrinkEntry[A: Type]: Expr[Shrink[A]] = deriveShrink[A]

  def deriveShrinkOnCompanion[A: Type](@unused companion: Expr[Shrink.type]): Expr[Shrink[A]] = deriveShrink[A]
}
