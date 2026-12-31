package hearth.kindlings.yamlderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.yamlderivation.{KindlingsYamlCodec, KindlingsYamlEncoder}

trait EncoderUseImplicitWhenAvailableRuleImpl {
  this: EncoderMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object EncoderUseImplicitWhenAvailableRule extends EncoderDerivationRule("use implicit when available") {

    implicit private lazy val KindlingsYamlEncoderModule: Type[KindlingsYamlEncoder.type] =
      Type.of[KindlingsYamlEncoder.type]
    implicit private lazy val KindlingsYamlCodecModule: Type[KindlingsYamlCodec.type] = Type.of[KindlingsYamlCodec.type]
    implicit private lazy val YamlEncoderModule: Type[org.virtuslab.yaml.YamlEncoder.type] =
      Type.of[org.virtuslab.yaml.YamlEncoder.type]

    lazy val ignoredImplicits: Seq[UntypedMethod] =
      Method.select[KindlingsYamlEncoder.type].implicitOnly.toUntypedList ++ Method
        .select[KindlingsYamlCodec.type]
        .implicitOnly
        .toUntypedList

    /** scala-yaml's `YamlEncoder.forMap` is not used for a map: Kindlings derives maps itself, so that keys go through
      * their key codecs (`YamlKeyEncoder`) instead of scala-yaml's `YamlEncoder[K]` (a user-provided instance for the
      * whole map type is still used).
      */
    lazy val ignoredImplicitsAndScalaYamlMaps: Seq[UntypedMethod] =
      ignoredImplicits ++ Method.select[org.virtuslab.yaml.YamlEncoder.type].named("forMap").toUntypedList

    def apply[A: EncoderCtx]: MIO[Rule.Applicability[Expr[org.virtuslab.yaml.Node]]] =
      Log.info(s"Attempting to use implicit YamlEncoder for ${Type[A].prettyPrint}") >> {
        if (ectx.derivedType.exists(_.Underlying =:= Type[A]))
          MIO.pure(
            Rule.yielded(s"The type ${Type[A].prettyPrint} is the type being derived, skipping implicit search")
          )
        else
          summonUserInstanceOrFail(Types.YamlEncoder[A], ignoredImplicitsAndScalaYamlMaps).flatMap {
            case Right(instanceExpr) => cacheAndUse[A](instanceExpr)
            case Left(reason)        => yieldUnsupported[A](reason)
          }
      }

    private def cacheAndUse[A: EncoderCtx](
        instanceExpr: Expr[org.virtuslab.yaml.YamlEncoder[A]]
    ): MIO[Rule.Applicability[Expr[org.virtuslab.yaml.Node]]] =
      Log.info(s"Found implicit encoder ${instanceExpr.prettyPrint}, caching it in the instance") >>
        ectx.cachedInstance[A](instanceExpr).map { cached =>
          Rule.matched(Expr.quote {
            Expr.splice(cached).asNode(Expr.splice(ectx.value))
          })
        }

    private def yieldUnsupported[A: EncoderCtx](
        reason: String
    ): MIO[Rule.Applicability[Expr[org.virtuslab.yaml.Node]]] =
      MIO.pure(
        Rule.yielded(
          s"The type ${Type[A].prettyPrint} does not have an implicit YamlEncoder instance: $reason"
        )
      )
  }
}
