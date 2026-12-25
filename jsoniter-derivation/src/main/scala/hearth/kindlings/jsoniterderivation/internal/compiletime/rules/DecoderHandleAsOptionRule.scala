package hearth.kindlings.jsoniterderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.jsoniterderivation.internal.runtime.JsoniterDerivationUtils
import com.github.plokhotnyuk.jsoniter_scala.core.JsonReader

trait DecoderHandleAsOptionRuleImpl {
  this: CodecMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object DecoderHandleAsOptionRule extends DecoderDerivationRule("handle as Option when possible") {

    def apply[A: DecoderCtx]: MIO[Rule.Applicability[Expr[A]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as Option") >> {
        Type[A] match {
          case _ if nullableUnionUnderlying[A].isDefined =>
            // `T | Null` (not via the helper cache: `String | Null` =:= `String` would find this helper): `null` or a `T`
            val underlying = nullableUnionUnderlying[A].get
            import underlying.Underlying as U
            deriveDecoderViaRules[U](using dctx.nest[U](dctx.reader)).map { decodeU =>
              Rule.matched(Expr.quote {
                if (Expr.splice(dctx.reader).isNextToken('n'.toByte)) {
                  // (`readNullOrError` rejects a `null` default)
                  val _ = Expr.splice(dctx.reader).readNullOrError[Boolean](true, "expected value or null")
                  null.asInstanceOf[A]
                } else {
                  Expr.splice(dctx.reader).rollbackToken()
                  Expr.splice(decodeU).asInstanceOf[A]
                }
              })
            }
          case IsOption(isOption) =>
            import isOption.Underlying as Inner
            implicit val JsonReaderT: Type[JsonReader] = CTypes.JsonReader
            val isNested = Inner match {
              case IsOption(_) => true
              case _           => false
            }

            if (!isNested)
              // A plain `Option`: read in place (as `JsonCodecMaker` does), not by `readOption` with a function value
              // allocated per decode.
              deriveDecoderRecursively[Inner](using dctx.nest[Inner](dctx.reader)).map { decodeInner =>
                Rule.matched(Expr.quote {
                  if (Expr.splice(dctx.reader).isNextToken('n'.toByte))
                    Expr.splice(dctx.reader).readNullOrError[A](None.asInstanceOf[A], "expected value or null")
                  else {
                    Expr.splice(dctx.reader).rollbackToken()
                    new Some(Expr.splice(decodeInner)).asInstanceOf[A]
                  }
                })
              }
            else
              LambdaBuilder
                .of1[JsonReader]("innerReader")
                .traverse(innerReaderExpr => decodeNestedOption[Inner](using dctx.nest[Inner](innerReaderExpr)))
                .map { builder =>
                  val decodeFn = builder.build[Inner]
                  // `skipNestedOptionValues`: a JSON `null` decodes as `Some(None)` (jsoniter-scala, Spec ~1362), unless
                  // `distinguishNullAndMissingNestedOptions` is off (then `None`, as a missing field)
                  implicit val BooleanT: Type[Boolean] = CTypes.Boolean
                  val skipNested: Expr[Boolean] = dctx.evaluatedConfig match {
                    case Some(c) => Expr(c.skipNestedOptionValues && c.distinguishNullAndMissingNestedOptions)
                    case None    =>
                      Expr.quote {
                        val c = Expr.splice(dctx.config)
                        c.skipNestedOptionValues && c.distinguishNullAndMissingNestedOptions
                      }
                  }
                  Rule.matched(Expr.quote {
                    JsoniterDerivationUtils
                      .readNestedOption(Expr.splice(dctx.reader), Expr.splice(skipNested))(Expr.splice(decodeFn))
                      .asInstanceOf[A]
                  })
                }

          case _ =>
            MIO.pure(Rule.yielded(s"The type ${Type[A].prettyPrint} is not an Option"))
        }
      }

    /** Inverse of `EncoderHandleAsOptionRule.encodeNestedOption`. */
    @scala.annotation.nowarn("msg=is never used")
    private def decodeNestedOption[O: DecoderCtx]: MIO[Expr[O]] = {
      implicit val JsonReaderT: Type[JsonReader] = CTypes.JsonReader
      val skipNested: Option[Boolean] = dctx.evaluatedConfig.map(_.skipNestedOptionValues)
      val asPlainOption: MIO[Option[Expr[O]]] =
        if (skipNested.contains(false)) MIO.pure(None) else deriveDecoderRecursively[O].map(Some(_))
      val asAdt: MIO[Option[Expr[O]]] =
        if (skipNested.contains(true)) MIO.pure(None)
        else
          Type[O] match {
            case IsOption(isOption) =>
              import isOption.Underlying as Value
              val valueIsOption = Value match {
                case IsOption(_) => true
                case _           => false
              }
              LambdaBuilder
                .of1[JsonReader]("valueReader")
                .traverse { valueReaderExpr =>
                  if (valueIsOption) decodeNestedOption[Value](using dctx.nest[Value](valueReaderExpr))
                  else deriveDecoderRecursively[Value](using dctx.nest[Value](valueReaderExpr))
                }
                .map { builder =>
                  val decodeFn = builder.build[Value]
                  Some(Expr.quote {
                    JsoniterDerivationUtils
                      .readNestedOptionAsAdt[Value](Expr.splice(dctx.reader), Expr.splice(dctx.config))(
                        Expr.splice(decodeFn)
                      )
                      .asInstanceOf[O]
                  })
                }
            case _ => MIO.pure(None)
          }
      asPlainOption.flatMap(p => asAdt.map(a => (p, a))).flatMap {
        case (Some(plain), Some(adt)) =>
          MIO.pure(Expr.quote {
            if (Expr.splice(dctx.config).skipNestedOptionValues) Expr.splice(plain) else Expr.splice(adt)
          })
        case (Some(plain), None) => MIO.pure(plain)
        case (None, Some(adt))   => MIO.pure(adt)
        case (None, None)        => MIO.fail(new IllegalStateException(s"${Type[O].prettyPrint} is not an Option"))
      }
    }
  }
}
