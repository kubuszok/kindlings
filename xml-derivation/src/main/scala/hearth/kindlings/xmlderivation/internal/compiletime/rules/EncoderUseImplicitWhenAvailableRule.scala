package hearth.kindlings.xmlderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.xmlderivation.{KindlingsXmlCodec, KindlingsXmlEncoder}

trait EncoderUseImplicitWhenAvailableRuleImpl {
  this: EncoderMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object EncoderUseImplicitWhenAvailableRule extends EncoderDerivationRule("use implicit when available") {

    implicit private lazy val KindlingsXmlEncoderModule: Type[KindlingsXmlEncoder.type] =
      Type.of[KindlingsXmlEncoder.type]
    implicit private lazy val KindlingsXmlCodecModule: Type[KindlingsXmlCodec.type] = Type.of[KindlingsXmlCodec.type]

    lazy val ignoredImplicits: Seq[UntypedMethod] =
      Method.select[KindlingsXmlEncoder.type].implicitOnly.toUntypedList ++ Method
        .select[KindlingsXmlCodec.type]
        .implicitOnly
        .toUntypedList

    private val userEncoders = scala.collection.mutable.Map.empty[String, Boolean]

    /** Whether a type has a user-provided `XmlEncoder` (memoized; never the type being derived). */
    def hasUserEncoder(derivedType: Option[??]): ?? => Boolean = { tpe =>
      import tpe.Underlying as T
      !derivedType.exists(_.Underlying =:= Type[T]) && userEncoders.getOrElseUpdate(
        Type[T].plainPrint,
        Types.XmlEncoder[T].summonExprIgnoring(ignoredImplicits*).toEither.isRight
      )
    }

    def apply[A: EncoderCtx]: MIO[Rule.Applicability[Expr[scala.xml.Elem]]] =
      Log.info(s"Attempting to use implicit XmlEncoder for ${Type[A].prettyPrint}") >> {
        if (ectx.derivedType.exists(_.Underlying =:= Type[A]))
          MIO.pure(
            Rule.yielded(s"The type ${Type[A].prettyPrint} is the type being derived, skipping implicit search")
          )
        else
          summonUserInstanceOrFail(Types.XmlEncoder[A], ignoredImplicits).flatMap {
            case Right(instanceExpr) => cacheAndUse[A](instanceExpr)
            case Left(reason)        => yieldUnsupported[A](reason)
          }
      }

    @scala.annotation.nowarn("msg=is never used")
    private def cacheAndUse[A: EncoderCtx](
        instanceExpr: Expr[hearth.kindlings.xmlderivation.XmlEncoder[A]]
    ): MIO[Rule.Applicability[Expr[scala.xml.Elem]]] = {
      implicit val EncoderAT: Type[hearth.kindlings.xmlderivation.XmlEncoder[A]] = Types.XmlEncoder[A]
      val publicInstance: Expr[hearth.kindlings.xmlderivation.XmlEncoder[A]] =
        instanceExpr.upcast[hearth.kindlings.xmlderivation.XmlEncoder[A]]
      Log.info(s"Found implicit XML encoder ${instanceExpr.prettyPrint}, using directly") >>
        MIO.pure(Rule.matched(Expr.quote {
          Expr.splice(publicInstance).encode(Expr.splice(ectx.value), Expr.splice(ectx.elementName))
        }))
    }

    private def yieldUnsupported[A: EncoderCtx](reason: String): MIO[Rule.Applicability[Expr[scala.xml.Elem]]] =
      MIO.pure(
        Rule.yielded(
          s"The type ${Type[A].prettyPrint} does not have an implicit XmlEncoder instance: $reason"
        )
      )
  }

}
