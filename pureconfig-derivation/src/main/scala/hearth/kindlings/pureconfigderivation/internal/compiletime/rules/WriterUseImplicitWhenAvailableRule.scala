package hearth.kindlings.pureconfigderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import com.typesafe.config.ConfigValue
import hearth.kindlings.pureconfigderivation.{KindlingsConfigConvert, KindlingsConfigWriter}
import pureconfig.ConfigWriter

trait WriterUseImplicitWhenAvailableRuleImpl {
  this: WriterMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object WriterUseImplicitWhenAvailableRule extends WriterDerivationRule("use implicit when available") {

    implicit private lazy val KindlingsConfigWriterModule: Type[KindlingsConfigWriter.type] =
      Type.of[KindlingsConfigWriter.type]
    implicit private lazy val KindlingsConfigConvertModule: Type[KindlingsConfigConvert.type] =
      Type.of[KindlingsConfigConvert.type]

    /** See [[ReaderUseImplicitWhenAvailableRule.ignoredImplicits]] for the rationale on which auto-derivation surfaces
      * are filtered.
      */
    lazy val ignoredImplicits: Seq[UntypedMethod] =
      Method.select[KindlingsConfigWriter.type].implicitOnly.toUntypedList ++ Method
        .select[KindlingsConfigConvert.type]
        .implicitOnly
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
