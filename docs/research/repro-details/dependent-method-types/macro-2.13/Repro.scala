//> using scala 2.13.18
//> using dep com.kubuszok::hearth:0.4.5-29-g7665242-SNAPSHOT
//> using repository https://central.sonatype.com/repository/maven-snapshots
//> using options -Xsource:3
//> using file ../shared/ReproImpl.scala
package repro

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

object Repro {
  def forward[A](src: A): A = macro ReproMacros.forwardImpl[A]
  def forwardCasting[A](src: A): A = macro ReproMacros.forwardCastingImpl[A]
}

class ReproMacros(val c: blackbox.Context) extends hearth.MacroCommonsScala2 with ReproImpl {
  def forwardImpl[A: c.WeakTypeTag](src: c.Expr[A]): c.Expr[A] = forward[A](src, castToExpected = false)
  def forwardCastingImpl[A: c.WeakTypeTag](src: c.Expr[A]): c.Expr[A] = forward[A](src, castToExpected = true)
}
