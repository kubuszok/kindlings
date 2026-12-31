package hearth.kindlings.xmlderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.xmlderivation.{KindlingsXmlCodec, KindlingsXmlDecoder, XmlDecodingError}

trait DecoderUseImplicitWhenAvailableRuleImpl {
  this: DecoderMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object DecoderUseImplicitWhenAvailableRule extends DecoderDerivationRule("use implicit when available") {

    implicit private lazy val KindlingsXmlDecoderModule: Type[KindlingsXmlDecoder.type] =
      Type.of[KindlingsXmlDecoder.type]
    implicit private lazy val KindlingsXmlCodecModule: Type[KindlingsXmlCodec.type] = Type.of[KindlingsXmlCodec.type]

    lazy val ignoredImplicits: Seq[UntypedMethod] =
      Method.select[KindlingsXmlDecoder.type].implicitOnly.toUntypedList ++ Method
        .select[KindlingsXmlCodec.type]
        .implicitOnly
        .toUntypedList

    private val userDecoders = scala.collection.mutable.Map.empty[String, Boolean]

    /** Whether a type has a user-provided `XmlDecoder` (memoized; never the type being derived). */
    def hasUserDecoder(derivedType: Option[??]): ?? => Boolean = { tpe =>
      import tpe.Underlying as T
      !derivedType.exists(_.Underlying =:= Type[T]) && userDecoders.getOrElseUpdate(
        Type[T].plainPrint,
        DTypes.XmlDecoder[T].summonExprIgnoring(ignoredImplicits*).toEither.isRight
      )
    }

    def apply[A: DecoderCtx]: MIO[Rule.Applicability[Expr[Either[XmlDecodingError, A]]]] =
      Log.info(s"Attempting to use implicit XmlDecoder for ${Type[A].prettyPrint}") >> {
        if (dctx.derivedType.exists(_.Underlying =:= Type[A]))
          MIO.pure(
            Rule.yielded(s"The type ${Type[A].prettyPrint} is the type being derived, skipping implicit search")
          )
        else
          summonUserInstanceOrFail(DTypes.XmlDecoder[A], ignoredImplicits).flatMap {
            case Right(instanceExpr) => cacheAndUse[A](instanceExpr)
            case Left(reason)        => yieldUnsupported[A](reason)
          }
      }

    @scala.annotation.nowarn("msg=is never used")
    private def cacheAndUse[A: DecoderCtx](
        instanceExpr: Expr[hearth.kindlings.xmlderivation.XmlDecoder[A]]
    ): MIO[Rule.Applicability[Expr[Either[XmlDecodingError, A]]]] = {
      implicit val EitherT: Type[Either[XmlDecodingError, A]] = DTypes.DecoderResult[A]
      implicit val XmlDecodingErrorT: Type[XmlDecodingError] = DTypes.XmlDecodingError
      implicit val ElemT: Type[scala.xml.Elem] = DTypes.Elem
      implicit val DecoderAT: Type[hearth.kindlings.xmlderivation.XmlDecoder[A]] = DTypes.XmlDecoder[A]
      val publicInstance: Expr[hearth.kindlings.xmlderivation.XmlDecoder[A]] =
        instanceExpr.upcast[hearth.kindlings.xmlderivation.XmlDecoder[A]]
      Log.info(s"Found implicit XML decoder ${instanceExpr.prettyPrint}, using directly") >>
        MIO.pure(Rule.matched(Expr.quote {
          Expr.splice(publicInstance).decode(Expr.splice(dctx.elem))
        }))
    }

    private def yieldUnsupported[A: DecoderCtx](
        reason: String
    ): MIO[Rule.Applicability[Expr[Either[XmlDecodingError, A]]]] =
      MIO.pure(
        Rule.yielded(
          s"The type ${Type[A].prettyPrint} does not have an implicit XmlDecoder instance: $reason"
        )
      )
  }

}
