package hearth.kindlings.avroderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.avroderivation.AvroEncoder

trait AvroEncoderUseImplicitWhenAvailableRuleImpl {
  this: EncoderMacrosImpl & MacroCommons & StdExtensions & SchemaForMacrosImpl & AnnotationSupport =>

  object AvroEncoderUseImplicitWhenAvailableRule extends EncoderDerivationRule("use implicit when available") {

    implicit private lazy val AvroEncoderModule: Type[AvroEncoder.type] = Type.of[AvroEncoder.type]

    /** See [[AvroDecoderUseImplicitWhenAvailableRule.ignoredImplicits]] for the rationale: avro-derivation depends only
      * on the pure Java `org.apache.avro:avro` library, so no third-party Scala auto-derivation surface needs to be
      * excluded.
      */
    lazy val ignoredImplicits: Seq[UntypedMethod] =
      Method.select[AvroEncoder.type].implicitOnly.toUntypedList

    def apply[A: EncoderCtx]: MIO[Rule.Applicability[Expr[Any]]] =
      Log.info(s"Attempting to use implicit AvroEncoder for ${Type[A].prettyPrint}") >> {
        if (ectx.derivedType.exists(_.Underlying =:= Type[A]))
          MIO.pure(
            Rule.yielded(s"The type ${Type[A].prettyPrint} is the type being derived, skipping implicit search")
          )
        else
          summonUserInstanceOrFail(EncTypes.AvroEncoder[A], ignoredImplicits).flatMap {
            case Right(instanceExpr) => cacheAndUse[A](instanceExpr)
            case Left(reason)        =>
              // a user's generic instance that needs instances this derivation derives (e.g. `AvroEncoder[Page[Item]]`
              // built from a derived `AvroEncoder[Item]`): always the case on Scala 2.13, where the implicit `derived`
              // is not expanded inside another avro derivation (on Scala 3 the search above finds it with the nested
              // `AvroEncoder.derived[Item]`)
              completeUserInstance[AvroEncoder, A](EncTypes.AvroEncoder, ignoredImplicits)(dependencyEncoder[A])
                .flatMap {
                  case Some(instanceExpr) => cacheAndUse[A](instanceExpr)
                  case None               =>
                    MIO.pure(
                      Rule.yielded(
                        s"The type ${Type[A].prettyPrint} does not have an implicit AvroEncoder instance: $reason"
                      )
                    )
                }
          }
      }

    private def cacheAndUse[A: EncoderCtx](instanceExpr: Expr[AvroEncoder[A]]): MIO[Rule.Applicability[Expr[Any]]] =
      // a lazy val of the instance: resolved once, not on every encoded value
      Log.info(s"Found implicit encoder ${instanceExpr.prettyPrint}, caching it in the instance") >>
        ectx
          .getInstance[A]
          .flatMap {
            case Some(cached) => MIO.pure(cached)
            case None         => ectx.setInstance[A](instanceExpr) >> ectx.getInstance[A].map(_.get)
          }
          .map { cached =>
            Rule.matched(Expr.quote {
              Expr.splice(cached).encode(Expr.splice(ectx.value))
            })
          }

    /** The derived `AvroEncoder[B]` that a user's instance needs: the cached encoding helper of `B` and its schema
      * wrapped in an instance (a lazy val of the instance being derived), so a recursive type passes its own encoding.
      */
    @scala.annotation.nowarn("msg=is never used")
    private def dependencyEncoder[A](implicit outer: EncoderCtx[A]): DependencyInstance[AvroEncoder] =
      new DependencyInstance[AvroEncoder] {
        def apply[B: Type]: MIO[Expr[AvroEncoder[B]]] = {
          val ctx: EncoderCtx[B] = outer.nest[B](Expr.quote(null.asInstanceOf[B]))
          ctx.getInstance[B].flatMap {
            case Some(cached) => MIO.pure(cached)
            case None         =>
              implicit val AnyT: Type[Any] = EncTypes.Any
              implicit val SchemaT: Type[org.apache.avro.Schema] = EncTypes.Schema
              val configExpr = ctx.schemaConfig
              for {
                _ <- deriveEncoderRecursively[B](using ctx)
                helper <- ctx.getHelper[B]
                encode = helper.get
                schema <- cachedEncodeSchema[B](using Type[B], ctx)
                _ <- ctx.setInstance[B](Expr.quote {
                  hearth.kindlings.avroderivation.internal.runtime.AvroDerivationFactories.encoderInstance[B](
                    Expr.splice(schema),
                    (b: B) => {
                      val _ = b
                      Expr.splice(encode(Expr.quote(b), configExpr))
                    }
                  )
                })
                cached <- ctx.getInstance[B]
              } yield cached.get
          }
        }
      }
  }
}
