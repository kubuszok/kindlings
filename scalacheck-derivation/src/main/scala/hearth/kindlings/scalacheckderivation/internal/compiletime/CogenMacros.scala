package hearth.kindlings.scalacheckderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.std.StdExtensions

@CrossMacroBundle
private[scalacheckderivation] trait CogenMacros extends ArbitraryMacrosImpl with CogenMacrosImpl {
  this: MacroCommons & StdExtensions & LoadStandardExtensionsOnce =>

  override protected def derivationPolicyTypeClassName: String = "Cogen"
}
