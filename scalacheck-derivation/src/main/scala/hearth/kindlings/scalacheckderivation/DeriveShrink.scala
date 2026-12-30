package hearth.kindlings.scalacheckderivation

import org.scalacheck.Shrink as ScalaCheckShrink

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.ShrinkMacrosImpl

object DeriveShrink {

  /** Derives a Shrink instance for type A.
    *
    * Supports:
    *   - Case classes (shrinks each field independently)
    *   - Sealed traits / enums (shrinks the current variant)
    *   - Collections and Option types
    *   - Singletons (empty shrink stream)
    *
    * @tparam A
    *   the type for which to derive a Shrink instance
    * @return
    *   a Shrink[A] instance
    */
  @CrossMacro
  def derived[A]: ScalaCheckShrink[A] = CrossMacroBundle[ShrinkMacrosImpl](_.deriveShrink[A])
}
