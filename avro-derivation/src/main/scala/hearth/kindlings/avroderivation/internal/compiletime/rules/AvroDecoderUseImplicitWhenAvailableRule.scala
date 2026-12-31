package hearth.kindlings.avroderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.avroderivation.AvroDecoder

trait AvroDecoderUseImplicitWhenAvailableRuleImpl {
  this: DecoderMacrosImpl & MacroCommons & StdExtensions & SchemaForMacrosImpl & AnnotationSupport =>

  object AvroDecoderUseImplicitWhenAvailableRule extends DecoderDerivationRule("use implicit when available") {

    implicit private lazy val AvroDecoderModule: Type[AvroDecoder.type] = Type.of[AvroDecoder.type]

    /** Methods to exclude from `summonExprIgnoring` to prevent infinite macro expansion when a user imports our own
      * auto-derivation methods (e.g. `AvroDecoder.derived`). The list intentionally only includes methods from the
      * kindlings `AvroDecoder` companion: avro-derivation depends solely on `org.apache.avro:avro` (the pure Java
      * library), which has no Scala-side implicit auto-derivation surface — there is no third-party library equivalent
      * (like circe-generic-auto or jsoniter-scala-macros) whose `derived`/`gen` methods could recurse via implicit
      * search. If avro4s or another auto-derivation library is ever added as a dependency, its derivation entry points
      * must be added here.
      */
    lazy val ignoredImplicits: Seq[UntypedMethod] =
      Method.select[AvroDecoder.type].implicitOnly.toUntypedList

    def apply[A: DecoderCtx]: MIO[Rule.Applicability[Expr[A]]] =
      Log.info(s"Attempting to use implicit AvroDecoder for ${Type[A].prettyPrint}") >> {
        if (dctx.derivedType.exists(_.Underlying =:= Type[A]))
          MIO.pure(
            Rule.yielded(s"The type ${Type[A].prettyPrint} is the type being derived, skipping implicit search")
          )
        else
          summonUserInstanceOrFail(DecTypes.AvroDecoder[A], ignoredImplicits).flatMap {
            case Right(instanceExpr) => cacheAndUse[A](instanceExpr)
            case Left(reason)        =>
              // a user's generic instance that needs instances this derivation derives (e.g. `AvroDecoder[Page[Item]]`
              // built from a derived `AvroDecoder[Item]`), see `AvroEncoderUseImplicitWhenAvailableRule`
              completeUserInstance[AvroDecoder, A](DecTypes.AvroDecoder, ignoredImplicits)(dependencyDecoder[A])
                .flatMap {
                  case Some(instanceExpr) => cacheAndUse[A](instanceExpr)
                  case None               =>
                    MIO.pure(
                      Rule.yielded(
                        s"The type ${Type[A].prettyPrint} does not have an implicit AvroDecoder instance: $reason"
                      )
                    )
                }
          }
      }

    private def cacheAndUse[A: DecoderCtx](instanceExpr: Expr[AvroDecoder[A]]): MIO[Rule.Applicability[Expr[A]]] =
      // a lazy val of the instance: resolved once, not on every decoded value
      Log.info(s"Found implicit decoder ${instanceExpr.prettyPrint}, caching it in the instance") >>
        dctx
          .getInstance[A]
          .flatMap {
            case Some(cached) => MIO.pure(cached)
            case None         => dctx.setInstance[A](instanceExpr) >> dctx.getInstance[A].map(_.get)
          }
          .map { cached =>
            Rule.matched(Expr.quote {
              Expr.splice(cached).decode(Expr.splice(dctx.avroValue))
            })
          }

    /** The derived `AvroDecoder[B]` that a user's instance needs: the decoder of a field of type `B` (the cached
      * decoding helper of `B` and its schema wrapped in an instance, a lazy val of the instance being derived).
      */
    private def dependencyDecoder[A: DecoderCtx]: DependencyInstance[AvroDecoder] =
      new DependencyInstance[AvroDecoder] {
        def apply[B: Type]: MIO[Expr[AvroDecoder[B]]] = deriveFieldDecoder[B]
      }
  }
}
