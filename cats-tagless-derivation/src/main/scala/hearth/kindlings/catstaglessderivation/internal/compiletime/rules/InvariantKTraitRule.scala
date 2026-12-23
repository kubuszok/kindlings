package hearth.kindlings.catstaglessderivation.internal.compiletime
package rules

import hearth.fp.DirectStyle.runSafe
import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

trait InvariantKTraitRuleImpl {
  this: InvariantKMacrosImpl & MacroCommons & StdExtensions =>

  import hearth.kindlings.catstaglessderivation.internal.runtime.CatsTaglessFactories

  object InvariantKTraitRule extends InvariantKDerivationRule("InvariantK as trait") {
    def apply[Alg[_[_]]: InvariantKCtx]: MIO[Rule.Applicability[Expr[cats.tagless.InvariantK[Alg]]]] = {
      val WCtor1Ctor = mkWCtor1
      val AlgWCtor1Type = ikctx.algCtorK1.apply[CatsTaglessFactories.WCtor1](using WCtor1Ctor)

      AnonymousInstance.parse(using AlgWCtor1Type).toEither match {
        case Right(_) =>
          implicit val IKAlgType: Type[cats.tagless.InvariantK[Alg]] = ikctx.invariantKAlgType
          for {
            _ <- MIO.scope {
              runSafe {
                ikctx.cache.buildCachedWith(
                  "cached-invariantk-instance",
                  ValDefBuilder.ofLazy[cats.tagless.InvariantK[Alg]](
                    s"invariantK_${ikctx.invariantKAlgType.shortName}"
                  )
                )(_ => buildInvariantKTraitExpr[Alg])
              }
            }
            result <- InvariantKUseCachedRule[Alg]
          } yield result
        case Left(reason) =>
          MIO.pure(Rule.yielded(reason.toString))
      }
    }
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def buildInvariantKTraitExpr[Alg[_[_]]](implicit
      ctx: InvariantKCtx[Alg],
      scope: hearth.fp.DirectStyleScope[hearth.fp.effect.MIO]
  ): Expr[cats.tagless.InvariantK[Alg]] = {
    implicit val AlgCtorK1: Type.CtorK1[Alg] = ctx.algCtorK1
    implicit val IKAlgType: Type[cats.tagless.InvariantK[Alg]] = ctx.invariantKAlgType
    Expr.quote {
      CatsTaglessFactories.invariantKInstance[Alg] {
        (
            af: Alg[CatsTaglessFactories.WCtor1],
            fk: cats.arrow.FunctionK[CatsTaglessFactories.WCtor1, CatsTaglessFactories.WCtor2],
            gk: cats.arrow.FunctionK[CatsTaglessFactories.WCtor2, CatsTaglessFactories.WCtor1]
        ) =>
          val _ = af
          val _ = fk
          val _ = gk
          Expr.splice {
            runSafe {
              deriveInvariantKTraitBody[Alg](
                Expr.quote(af),
                Expr.quote(fk).asInstanceOf[Expr[Any]],
                Expr.quote(gk).asInstanceOf[Expr[Any]]
              )
            }
          }
      }
    }
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private[compiletime] def deriveInvariantKTraitBody[Alg[_[_]]](
      afExpr0: Expr[Alg[CatsTaglessFactories.WCtor1]],
      fkExpr0: Expr[Any],
      gkExpr0: Expr[Any]
  )(implicit ctx: InvariantKCtx[Alg]): MIO[Expr[Alg[CatsTaglessFactories.WCtor2]]] = {
    val AlgCtorK1 = ctx.algCtorK1
    buildTraitAlgebra[Alg](
      "InvariantK",
      AlgCtorK1,
      AlgCtorK1.apply[CatsTaglessFactories.WCtor2](using mkWCtor2).asInstanceOf[Type[Any]],
      List(AlgCtorK1.apply[CatsTaglessFactories.WCtor1](using mkWCtor1).asInstanceOf[Type[Any]]),
      TraitOp.ImapK(afExpr0.asInstanceOf[Expr[Any]], fkExpr0, gkExpr0),
      invariantKNestedDeriver(ctx.cache, ctx.derivedType)
    ).map(_.asInstanceOf[Expr[Alg[CatsTaglessFactories.WCtor2]]])
  }
}
