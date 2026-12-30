package hearth.kindlings.scalacheckderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.{ArbitraryMacros, CogenMacros, ShrinkMacrosImpl}
import org.scalacheck.{Arbitrary, Cogen, Shrink}

/** Named after the Scala 2.13 version only, which it used to be: renaming it would break binary compatibility. */
trait ScalaCheckDerivationScala2Extensions {

  implicit class ArbitraryDerived(private val companion: Arbitrary.type) {
    @CrossMacro
    def derived[A]: Arbitrary[A] = CrossMacroBundle[ArbitraryMacros](_.deriveArbitrary[A])
  }

  implicit class ShrinkDerived(private val companion: Shrink.type) {
    @CrossMacro
    def derived[A]: Shrink[A] = CrossMacroBundle[ShrinkMacrosImpl](_.deriveShrink[A])
  }

  implicit class CogenDerived(private val companion: Cogen.type) {
    @CrossMacro
    def derived[A]: Cogen[A] = CrossMacroBundle[CogenMacros](_.deriveCogen[A])
  }
}

object extensions extends ScalaCheckDerivationScala2Extensions
