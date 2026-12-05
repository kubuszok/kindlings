package hearth.kindlings.sconfigderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.sconfigderivation.internal.runtime.SConfigDerivationUtils
import org.ekrich.config.ConfigValue

trait WriterHandleAsMapRuleImpl {
  this: WriterMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  @scala.annotation.nowarn("msg=Infinite loop")
  object WriterHandleAsMapRule extends WriterDerivationRule("handle as map when possible") {
    implicit val ConfigValueT: Type[ConfigValue] = WTypes.ConfigValue
    implicit val StringT: Type[String] = WTypes.String
    implicit val StringValuePairT: Type[(String, ConfigValue)] = Type.of[(String, ConfigValue)]

    def apply[A: WriterCtx]: MIO[Rule.Applicability[Expr[ConfigValue]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as a map") >> {
        Type[A] match {
          case IsMap(isMap) =>
            import isMap.Underlying as Pair
            deriveMapEntries[A, Pair](isMap.value)

          case _ =>
            MIO.pure(Rule.yielded(s"The type ${Type[A].prettyPrint} is not a map"))
        }
      }

    /** Whether the key is a plain `String` (used as is, the fast path): a `String` that is not a value type wrapping
      * one.
      */
    private def isPlainStringKey[K: Type]: Boolean = {
      implicit val StringT: Type[String] = WTypes.String
      (Type[K] <:< Type[String]) && (Type[K] match {
        case IsValueType(_) => false
        case _              => true
      })
    }

    // Exposed so the combined collection-or-map rule can call it after a single IsCollection parse.
    private[rules] def deriveMapEntries[A: WriterCtx, Pair: Type](
        isMap: IsMapOf[A, Pair]
    ): MIO[Rule.Applicability[Expr[ConfigValue]]] = {
      import isMap.{Key, Value}
      // `String` keys keep the fast path (the key is used as is) — but not a value type wrapping a `String` (an
      // AnyVal / opaque / Iron / neotype newtype over `String`): that one is written with its own `ConfigWriter`.
      // Any other key type is written with its own `ConfigWriter` — summoned or derived: a value type, an enum of
      // case objects, ... — and the written value becomes the object key when it is a string (issue #416).
      if (isPlainStringKey[Key])
        LambdaBuilder
          .of1[Pair]("pair")
          .traverse { pairExpr =>
            val keyExpr = isMap.key(pairExpr)
            val valueExpr = isMap.value(pairExpr)
            deriveWriterRecursively[Value](using wctx.nest(valueExpr)).map { valueResult =>
              Expr.quote {
                (Expr.splice(keyExpr).asInstanceOf[String], Expr.splice(valueResult))
              }
            }
          }
          .map { builder =>
            val pairLambda = builder.build[(String, ConfigValue)]
            val iterableExpr = isMap.asIterable(wctx.value)
            Rule.matched(Expr.quote {
              SConfigDerivationUtils.writeMappedPairs[Pair](
                Expr.splice(iterableExpr),
                Expr.splice(pairLambda)
              )
            })
          }
      else
        LambdaBuilder
          .of1[Pair]("pair")
          .traverse { pairExpr =>
            val keyExpr = isMap.key(pairExpr)
            val valueExpr = isMap.value(pairExpr)
            for {
              keyResult <- deriveWriterRecursively[Key](using wctx.nest(keyExpr))
              valueResult <- deriveWriterRecursively[Value](using wctx.nest(valueExpr))
            } yield Expr.quote {
              (
                SConfigDerivationUtils.keyToString(Expr.splice(keyResult)),
                Expr.splice(valueResult)
              )
            }
          }
          .map { builder =>
            val pairLambda = builder.build[(String, ConfigValue)]
            val iterableExpr = isMap.asIterable(wctx.value)
            Rule.matched(Expr.quote {
              SConfigDerivationUtils.writeMappedPairs[Pair](
                Expr.splice(iterableExpr),
                Expr.splice(pairLambda)
              )
            })
          }
    }
  }
}
