//> using scala 2.13.18
//> using dep com.kubuszok::hearth:0.4.5-41-g8cc76ea-SNAPSHOT
//> using repository https://central.sonatype.com/repository/maven-snapshots
//> using options -Xsource:3
package repro

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

object Repro {

  /** `new A { type T = src.T (when not fixed by a refinement); override def m = null.asInstanceOf[<result>] }` */
  def wrap[A](src: A): A = macro ReproMacros.wrapImpl[A]
}

class ReproMacros(val c: blackbox.Context) extends hearth.MacroCommonsScala2 {

  def wrapImpl[A: c.WeakTypeTag](src: c.Expr[A]): c.Expr[A] = {
    val ai = AnonymousInstance.parse[A].toEither match {
      case Right(ai)    => ai
      case Left(reason) => Environment.reportErrorAndAbort(s"AnonymousInstance.parse failed: $reason")
    }
    val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
      cm.method.asUntyped -> new OverrideBody {
        def apply(octx: OverrideContext): Expr_?? = {
          val r = octx.returnType
          import r.Underlying as R
          Expr.quote(null.asInstanceOf[R]).as_??
        }
      }
    }.toMap
    val typeMembers = ai.abstractTypeMembers
      .filterNot(_.isFixed)
      .map { member =>
        member.name -> AnonymousInstance.TypeMemberDefinition.SameAsIn(src.as_??)
      }
      .toMap
    ai.construct(None, Map.empty, overrides, typeMembers) match {
      case Right(expr) =>
        val params = ai.mustOverride.map { cm =>
          s"${cm.method.name}: totalParameters = ${cm.method.totalParameters.map(_.keys.toList)}"
        }
        Environment.reportInfo(s"generated: ${expr.plainPrint}\n${params.mkString("\n")}")
        expr
      case Left(errors) => Environment.reportErrorAndAbort(s"construct failed: ${errors.toVector.mkString(", ")}")
    }
  }
}
