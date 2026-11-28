//> using scala 3.8.4
//> using dep com.kubuszok::hearth:0.4.5-29-g7665242-SNAPSHOT
//> using plugin com.kubuszok::hearth-cross-quotes:0.4.5-29-g7665242-SNAPSHOT
//> using repository https://central.sonatype.com/repository/maven-snapshots
//> using file ../shared/ReproImpl.scala
package repro

import scala.quoted.Quotes

object Repro {
  inline def forward[A](inline src: A): A = ${ ReproMacros.forwardImpl[A]('src, false) }
  inline def forwardCasting[A](inline src: A): A = ${ ReproMacros.forwardImpl[A]('src, true) }
}

class ReproMacros(q: Quotes) extends hearth.MacroCommonsScala3(using q) with ReproImpl
object ReproMacros {
  def forwardImpl[A](src: scala.quoted.Expr[A], cast: Boolean)(using
      q: Quotes,
      A: scala.quoted.Type[A]
  ): scala.quoted.Expr[A] =
    new ReproMacros(q).forward[A](src, cast)
}
