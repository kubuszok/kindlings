package hearth.kindlings.catsderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.data.NonEmptyList
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

trait MonoidCaseClassRuleImpl {
  this: MonoidMacrosImpl & MacroCommons & StdExtensions =>

  @scala.annotation.nowarn("msg=is never used")
  object MonoidCaseClassRule extends MonoidDerivationRule("Monoid as case class") {
    def apply[A: MonoidCtx]: MIO[Rule.Applicability[MonoidDerivationResult[A]]] =
      CaseClass.parse[A].toEither match {
        case Right(caseClass) =>
          deriveMonoidCaseClassEmpty[A](caseClass).map { empty =>
            val combine: (Expr[A], Expr[A]) => MIO[Expr[A]] = (x, y) =>
              // The shared cache: the entry point emits its defs and lazy vals once, at the instance scope.
              deriveSemigroupRecursively[A](using SemigroupCtx(Type[A], x, y, moidctx.cache, moidctx.derivedType))
            Rule.matched(MonoidDerivationResult(empty, combine))
          }
        case Left(reason) =>
          MIO.pure(Rule.yielded(reason.toString))
      }

    private def deriveMonoidCaseClassEmpty[A: MonoidCtx](
        caseClass: CaseClass[A]
    ): MIO[Expr[A]] = {
      inaccessibleConstructorReason(caseClass.primaryConstructor, "Monoid", "") match {
        case Some(reason) =>
          val err = CatsDerivationError.CannotConstructResult(Type[A].prettyPrint, reason)
          return failDerivation(err)
        case None => // OK
      }
      val constructor = caseClass.primaryConstructor
      val fields = constructor.totalParameters.flatten.toList

      NonEmptyList.fromList(fields) match {
        case Some(fieldList) =>
          fieldList
            .traverse { case (fieldName, param) =>
              import param.tpe.Underlying as Field
              Log.namedScope(s"Deriving Monoid.empty for field $fieldName: ${Field.prettyPrint}") {
                deriveMonoidRecursively[Field](using MonoidCtx(Type.of[Field], moidctx.cache, moidctx.derivedType)).map {
                  result =>
                    (fieldName, result.empty.as_??)
                }
              }
            }
            .flatMap { emptyFields =>
              val fieldMap: Map[String, Expr_??] = emptyFields.toList.toMap
              constructInstanceFree(caseClass.primaryConstructor, "Constructor", s"empty ${Type[A].prettyPrint}")(
                fieldMap
              ).map(constructExpr => constructExpr.value.asInstanceOf[Expr[A]])
            }
        case None =>
          // No fields — construct empty instance
          constructInstanceFree(caseClass.primaryConstructor, "Constructor", s"empty ${Type[A].prettyPrint}")(Map.empty)
            .map(constructExpr => constructExpr.value.asInstanceOf[Expr[A]])
      }
    }
  }
}
