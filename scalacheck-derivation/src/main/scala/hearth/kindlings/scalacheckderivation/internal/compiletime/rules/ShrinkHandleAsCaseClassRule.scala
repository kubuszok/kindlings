package hearth.kindlings.scalacheckderivation.internal.compiletime
package rules

import hearth.fp.DirectStyle.runSafe
import hearth.MacroCommons
import hearth.fp.data.NonEmptyList
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import org.scalacheck.Shrink

trait ShrinkHandleAsCaseClassRuleImpl { this: ShrinkMacrosImpl & MacroCommons & StdExtensions =>

  object ShrinkHandleAsCaseClassRule extends ShrinkDerivationRule("handle as case class when possible") {
    def apply[A: ShrinkCtx]: MIO[Rule.Applicability[Expr[Shrink[A]]]] =
      CaseClass.parse[A].toEither match {
        case Right(caseClass) =>
          implicit val UnitT: Type[Unit] = ShrinkTypes.Unit
          implicit val ShrinkA: Type[Shrink[A]] = ShrinkTypes.Shrink[A]
          val defBuilder = ValDefBuilder.ofDef1[Unit, Shrink[A]](s"shrinkCaseClass_${Type[A].shortName}")
          for {
            _ <- shrinkctx.cache.forwardDeclare("cached-shrink-method", defBuilder)
            _ <- MIO.scope {
              runSafe(shrinkctx.cache.buildCachedWith("cached-shrink-method", defBuilder) { case (_, _) =>
                runSafe(deriveCaseClassShrink[A](caseClass))
              })
            }
            result <- ShrinkUseCachedRule[A]
          } yield result
        case Left(reason) =>
          MIO.pure(Rule.yielded(reason.toString))
      }

    @scala.annotation.nowarn
    private def deriveCaseClassShrink[A: ShrinkCtx](
        caseClass: CaseClass[A]
    ): MIO[Expr[Shrink[A]]] = {
      inaccessibleConstructorReason(caseClass.primaryConstructor, "Shrink", "e.g. Shrink.xmap(...)") match {
        case Some(reason) =>
          val err = ShrinkDerivationError.CannotConstructType(Type[A].prettyPrint, reason)
          return Log.error(err.message) >> MIO.fail(err)
        case None => // OK
      }
      inaccessibleCaseFieldsReason(caseClass) match {
        case Some(reason) =>
          val err = new hearth.kindlings.derivation.compiletime.CaseFieldValuesSupport.InaccessibleCaseField(reason)
          return Log.error(err.getMessage) >> MIO.fail(err)
        case None => // OK
      }
      val constructor = caseClass.primaryConstructor
      val fieldsList = constructor.totalParameters.flatten.toList
      implicit val ShrinkA: Type[Shrink[A]] = ShrinkTypes.Shrink[A]
      implicit val AnyT: Type[Any] = ShrinkTypes.Any
      implicit val ArrayAnyT: Type[Array[Any]] = ShrinkTypes.ArrayAny

      NonEmptyList.fromList(fieldsList) match {
        case None =>
          MIO.pure[Expr[Shrink[A]]](Expr.quote(_root_.org.scalacheck.Shrink.shrinkAny[A]))

        case Some(fields) =>
          // Derive Shrink for each field, capturing type-safe cast builders
          fields
            .parTraverse { case (fieldName, param) =>
              import param.tpe.Underlying as Field
              Log.namedScope(s"Deriving Shrink for field $fieldName: ${Type[Field].prettyPrint}") {
                deriveShrinkRecursively[Field](using shrinkctx.nest[Field]).map { shrinkExpr =>
                  val shrinkAny: Expr[Shrink[Any]] = Expr.quote(Expr.splice(shrinkExpr).asInstanceOf[Shrink[Any]])

                  // A cast to the field's type (not a `Shrink` witness, which would be evaluated again for every
                  // shrunk value)
                  val castFn: Expr[Any] => Expr_?? = (anyExpr: Expr[Any]) => castTo[Field](anyExpr).as_??
                  (fieldName, shrinkAny, castFn)
                }
              }
            }
            .flatMap { fieldData =>
              val shrinkList = fieldData.toList.map(_._2)
              val castFns = fieldData.toList.map(d => (d._1, d._3))
              val numFields = fieldsList.size
              val numFieldsExpr = Expr(numFields)

              // Build list of Shrink[Any]
              val shrinksListExpr: Expr[List[Shrink[Any]]] =
                listOf[Shrink[Any]](shrinkList)(using Type.of[Shrink[Any]])

              // Build reconstruct: Array[Any] => A using LambdaBuilder
              LambdaBuilder
                .of1[Array[Any]]("fields")
                .traverse { arrExpr =>
                  val fieldMap: Map[String, Expr_??] = castFns.zipWithIndex.map { case ((name, castFn), idx) =>
                    val elemExpr: Expr[Any] = Expr.quote(Expr.splice(arrExpr)(Expr.splice(Expr(idx))))
                    (name, castFn(elemExpr))
                  }.toMap
                  foldInstanceFree(caseClass.primaryConstructor, "Constructor")(
                    onTypes = _ => Map.empty,
                    onValues = _ => fieldMap
                  ) match {
                    case Right(constructExpr) => MIO.pure(constructExpr.value.asInstanceOf[Expr[A]])
                    case Left(error)          =>
                      val err = ShrinkDerivationError.CannotConstructType(Type[A].prettyPrint, error)
                      Log.error(err.message) >> MIO.fail(err)
                  }
                }
                .map { reconstructBuilder =>
                  val reconstructFn: Expr[Array[Any] => A] = reconstructBuilder.build[A]

                  Expr.quote {
                    hearth.kindlings.scalacheckderivation.internal.runtime.ShrinkUtils.shrinkCaseClass[A](
                      Expr.splice(shrinksListExpr),
                      (v: A) => {
                        val p = v.asInstanceOf[Product]
                        val arr = new Array[Any](Expr.splice(numFieldsExpr))
                        var i = 0
                        while (i < Expr.splice(numFieldsExpr)) {
                          arr(i) = p.productElement(i)
                          i += 1
                        }
                        arr
                      },
                      Expr.splice(reconstructFn)
                    )
                  }
                }
            }
      }
    }

    /** `value.asInstanceOf[F]` (a method of its own so that `F` is a type parameter in the quote). */
    private def castTo[F: Type](value: Expr[Any]): Expr[F] = Expr.quote(Expr.splice(value).asInstanceOf[F])
  }
}
