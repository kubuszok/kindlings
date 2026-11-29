package hearth.kindlings.jsoniterderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.fp.instances.*
import hearth.fp.syntax.*
import hearth.std.*

import com.github.plokhotnyuk.jsoniter_scala.core.JsonWriter

/** Tuples are JSON arrays, as in jsoniter-scala (`(1, "a")` is `[1,"a"]`). */
trait EncoderHandleAsTupleRuleImpl {
  this: CodecMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object EncoderHandleAsTupleRule extends EncoderDerivationRule("handle as tuple when possible") {

    @scala.annotation.nowarn("msg=is never used")
    def apply[A: EncoderCtx]: MIO[Rule.Applicability[Expr[Unit]]] =
      tupleElementTypes[A] match {
        case None =>
          // A tuple behind a recursive type alias (`type R = (Int, Option[R])`), which Hearth's `CaseClass` does not
          // parse: encoded as the tuple the alias stands for.
          unfoldRecursiveAlias[A].filter(isTupleType(_)) match {
            case Some(unfolded) =>
              import unfolded.Underlying as Unfolded
              deriveEncoderRecursively[Unfolded](using
                ectx.nest[Unfolded](Expr.quote(Expr.splice(ectx.value).asInstanceOf[Unfolded]))
              ).map(Rule.matched(_))
            case None => MIO.pure(Rule.yielded(s"The type ${Type[A].prettyPrint} is not a tuple"))
          }
        case Some(_) =>
          implicit val UnitT: Type[Unit] = CTypes.Unit
          implicit val JsonWriterT: Type[JsonWriter] = CTypes.JsonWriter
          // Generic tuples (Scala 3) are `CaseClass`es too (Hearth reads their synthetic `_1`..`_N` with
          // `productElement`); `EmptyTuple` is not a `CaseClass` and has no elements.
          val elementExprs: List[Expr_??] =
            CaseClass.parse[A].toOption.toList.flatMap(_.caseFieldValuesAt(ectx.value).toList.map(_._2))
          elementExprs
            .parTraverse { element =>
              import element.{Underlying as E, value as elementExpr}
              deriveEncoderRecursively[E](using ectx.nest(elementExpr))
            }
            .map { encoded =>
              val body = encoded.foldLeft(Expr.quote(()): Expr[Unit]) { (acc, e) =>
                Expr.quote {
                  Expr.splice(acc)
                  Expr.splice(e)
                }
              }
              Rule.matched(Expr.quote {
                Expr.splice(ectx.writer).writeArrayStart()
                Expr.splice(body)
                Expr.splice(ectx.writer).writeArrayEnd()
              })
            }
      }
  }
}
