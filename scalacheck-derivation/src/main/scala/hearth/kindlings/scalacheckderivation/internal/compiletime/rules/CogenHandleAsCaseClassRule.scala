package hearth.kindlings.scalacheckderivation.internal.compiletime
package rules

import hearth.fp.DirectStyle.runSafe
import hearth.MacroCommons
import hearth.fp.data.NonEmptyList
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import org.scalacheck.Cogen

trait CogenHandleAsCaseClassRuleImpl { this: CogenMacrosImpl & MacroCommons & StdExtensions =>

  object CogenHandleAsCaseClassRule extends CogenDerivationRule("handle as case class when possible") {
    def apply[A: CogenCtx]: MIO[Rule.Applicability[Expr[Cogen[A]]]] =
      CaseClass.parse[A].toEither match {
        case Right(caseClass) =>
          implicit val UnitT: Type[Unit] = CogenTypes.Unit
          implicit val CogenA: Type[Cogen[A]] = CogenTypes.Cogen[A]
          val defBuilder = ValDefBuilder.ofDef1[Unit, Cogen[A]](s"cogenCaseClass_${Type[A].shortName}")
          for {
            _ <- cogenctx.cache.forwardDeclare("cached-cogen-method", defBuilder)
            _ <- MIO.scope {
              runSafe(cogenctx.cache.buildCachedWith("cached-cogen-method", defBuilder) { case (_, _) =>
                runSafe(deriveCaseClassCogen[A](caseClass))
              })
            }
            result <- CogenUseCachedRule[A]
          } yield result
        case Left(reason) =>
          MIO.pure(Rule.yielded(reason.toString))
      }

    @scala.annotation.nowarn
    private def deriveCaseClassCogen[A: CogenCtx](
        caseClass: CaseClass[A]
    ): MIO[Expr[Cogen[A]]] = {
      inaccessibleCaseFieldsReason(caseClass) match {
        case Some(reason) =>
          val err = new hearth.kindlings.derivation.compiletime.CaseFieldValuesSupport.InaccessibleCaseField(reason)
          return Log.error(err.getMessage) >> MIO.fail(err)
        case None => // OK
      }
      val constructor = caseClass.primaryConstructor
      val fieldsList = constructor.totalParameters.flatten.toList
      implicit val CogenA: Type[Cogen[A]] = CogenTypes.Cogen[A]
      implicit val AnyT: Type[Any] = CogenTypes.Any

      NonEmptyList.fromList(fieldsList) match {
        case None =>
          // No fields — like scalacheck-shapeless / scalacheck-derived, which perturb with `Cogen[Unit]`.
          MIO.pure[Expr[Cogen[A]]](Expr.quote {
            hearth.kindlings.scalacheckderivation.internal.runtime.CogenUtils.cogenNoFields[A]
          })

        case Some(fields) =>
          // Derive Cogen for each field
          fields
            .parTraverse { case (fieldName, param) =>
              import param.tpe.Underlying as Field
              Log.namedScope(s"Deriving Cogen for field $fieldName: ${Type[Field].prettyPrint}") {
                deriveCogenRecursively[Field](using cogenctx.nest[Field]).map { cogenExpr =>
                  val cogenAny: Expr[Cogen[Any]] = Expr.quote(Expr.splice(cogenExpr).asInstanceOf[Cogen[Any]])
                  cogenAny
                }
              }
            }
            .map { fieldCogenData =>
              val cogenList = fieldCogenData.toList
              val numFields = fieldsList.size
              val numFieldsExpr = Expr(numFields)

              // Build list of Cogen[Any]
              val cogensListExpr: Expr[List[Cogen[Any]]] =
                listOf[Cogen[Any]](cogenList)(using Type.of[Cogen[Any]])

              // Tuples perturb like ScalaCheck's `Cogen.tupleN` (fields only); case classes like scalacheck-shapeless and
              // scalacheck-derived (fields, then `Cogen[Unit]`).
              val terminate = Expr(!Type[A].plainPrint.startsWith("scala.Tuple"))
              Expr.quote {
                hearth.kindlings.scalacheckderivation.internal.runtime.CogenUtils.cogenCaseClass[A](
                  Expr.splice(cogensListExpr),
                  Expr.splice(numFieldsExpr),
                  Expr.splice(terminate)
                )
              }
            }
      }
    }
  }
}
