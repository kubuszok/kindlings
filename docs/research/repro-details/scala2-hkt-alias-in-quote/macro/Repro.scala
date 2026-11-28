//> using scala 2.13.18
//> using dep com.kubuszok::hearth:0.4.5-29-g7665242-SNAPSHOT
//> using repository https://central.sonatype.com/repository/maven-snapshots
//> using plugin com.kubuszok::hearth-cross-quotes:0.4.5-29-g7665242-SNAPSHOT
//> using options -Xsource:3
package repro

import scala.language.experimental.macros
import scala.language.higherKinds
import scala.reflect.macros.blackbox

object W { type WCtor[A] = Any }

object Runtime {
  def inst[Alg[_[_]]](f: Alg[W.WCtor] => Alg[W.WCtor]): String = "ok"
}

object Repro {

  /** `Runtime.inst[Alg]((af: Alg[W.WCtor]) => af)`, quoted with Alg as a `Type.CtorK1`. */
  def quoted[Alg[_[_]]]: String = macro ReproMacros.quotedImpl[Alg]

  /** `new Alg[W.WCtor] { override def m(...) = null }` for every abstract method, as `Any`. */
  def stub[Alg[_[_]]]: Any = macro ReproMacros.stubImpl[Alg]
}

class ReproMacros(val c: blackbox.Context) extends hearth.MacroCommonsScala2 with ReproImpl {
  def stubImpl[Alg[_[_]]](implicit Alg: c.WeakTypeTag[Alg[Option]]): c.Expr[Any] = {
    val _ = Alg
    stub[Alg](Type.CtorK1.of[Alg])
  }
  def quotedImpl[Alg[_[_]]](implicit Alg: c.WeakTypeTag[Alg[Option]]): c.Expr[String] = {
    val _ = Alg
    quoted[Alg](Type.CtorK1.of[Alg])
  }
}

trait ReproImpl { this: hearth.MacroCommons =>
  def mkWCtor: Type.Ctor1[W.WCtor] = Type.Ctor1.of[W.WCtor]

  def quoted[Alg[_[_]]](ctor: Type.CtorK1[Alg]): Expr[String] = {
    implicit val AlgCtor: Type.CtorK1[Alg] = ctor
    val e = Expr.quote(Runtime.inst[Alg]((af: Alg[W.WCtor]) => af))
    Environment.reportInfo(e.prettyPrint)
    e
  }
  def stub[Alg[_[_]]](ctor: Type.CtorK1[Alg]): Expr[Any] = {
    implicit val AnyT: Type[Any] = Type.of[Any]
    implicit val WC: Type.Ctor1[W.WCtor] = mkWCtor
    implicit val AlgW: Type[Alg[W.WCtor]] = ctor.apply[W.WCtor]
    val ai =
      AnonymousInstance.parse[Alg[W.WCtor]].toEither.fold(e => Environment.reportErrorAndAbort(e.toString), identity)
    val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
      cm.method.asUntyped -> new OverrideBody {
        def apply(octx: OverrideContext): Expr_?? = Expr.quote(null.asInstanceOf[Any]).as_??
      }
    }.toMap
    val built =
      ai.construct(None, Map.empty, overrides).fold(e => Environment.reportErrorAndAbort(e.toString), identity)
    Environment.reportInfo(built.prettyPrint)
    built.upcast[Any]
  }
}
