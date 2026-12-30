package hearth.kindlings.scalacheckderivation

import org.scalacheck.Cogen as ScalaCheckCogen

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.CogenMacros

object DeriveCogen {

  /** Derives a Cogen instance for type A.
    *
    * Supports:
    *   - Case classes (perturbs seed with each field)
    *   - Sealed traits / enums (perturbs seed based on ordinal and variant)
    *   - Collections and Option types
    *   - Singletons (identity seed)
    *
    * @tparam A
    *   the type for which to derive a Cogen instance
    * @return
    *   a Cogen[A] instance
    */
  @CrossMacro
  def derived[A]: ScalaCheckCogen[A] = CrossMacroBundle[CogenMacros](_.deriveCogenEntry[A])
}
