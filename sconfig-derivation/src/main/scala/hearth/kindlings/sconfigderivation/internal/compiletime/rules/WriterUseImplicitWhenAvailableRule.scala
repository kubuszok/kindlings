package hearth.kindlings.sconfigderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.sconfigderivation.{ConfigCodec, ConfigWriter}
import org.ekrich.config.ConfigValue

trait WriterUseImplicitWhenAvailableRuleImpl {
  this: WriterMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object WriterUseImplicitWhenAvailableRule extends WriterDerivationRule("use implicit when available") {

    implicit private lazy val ConfigWriterModule: Type[ConfigWriter.type] = Type.of[ConfigWriter.type]
    implicit private lazy val ConfigCodecModule: Type[ConfigCodec.type] = Type.of[ConfigCodec.type]

    /** See [[ReaderUseImplicitWhenAvailableRule.ignoredImplicits]] for the rationale. */
    lazy val ignoredImplicits: Seq[UntypedMethod] =
      Method.select[ConfigWriter.type].named("derived").toUntypedList ++ Method
        .select[ConfigCodec.type]
        .named("derived")
        .toUntypedList

    def apply[A: WriterCtx]: MIO[Rule.Applicability[Expr[ConfigValue]]] =
      Log.info(s"Attempting to use implicit ConfigWriter for ${Type[A].prettyPrint}") >> {
        if (wctx.derivedType.exists(_.Underlying =:= Type[A]))
          MIO.pure(
            Rule.yielded(s"The type ${Type[A].prettyPrint} is the type being derived, skipping implicit search")
          )
        else
          summonUserInstanceOrFail(WTypes.ConfigWriter[A], ignoredImplicits).flatMap {
            case Right(instanceExpr) => cacheAndUse[A](instanceExpr)
            case Left(reason)        => yieldUnsupported[A](reason)
          }
      }

    private def cacheAndUse[A: WriterCtx](
        instanceExpr: Expr[ConfigWriter[A]]
    ): MIO[Rule.Applicability[Expr[ConfigValue]]] =
      Log.info(s"Found implicit writer ${instanceExpr.prettyPrint}, caching it in the instance") >>
        wctx.cachedInstance[A](instanceExpr).map { cached =>
          Rule.matched(Expr.quote {
            Expr.splice(cached).to(Expr.splice(wctx.value))
          })
        }

    private def yieldUnsupported[A: WriterCtx](
        reason: String
    ): MIO[Rule.Applicability[Expr[ConfigValue]]] =
      MIO.pure(
        Rule.yielded(
          s"The type ${Type[A].prettyPrint} does not have an implicit ConfigWriter instance: $reason"
        )
      )
  }
}
