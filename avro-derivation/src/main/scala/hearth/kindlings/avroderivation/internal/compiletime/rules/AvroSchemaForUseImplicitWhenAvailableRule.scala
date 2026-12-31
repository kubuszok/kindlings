package hearth.kindlings.avroderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.avroderivation.{AvroDecoder, AvroEncoder, AvroSchemaFor}
import org.apache.avro.Schema

trait AvroSchemaForUseImplicitWhenAvailableRuleImpl {
  this: SchemaForMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object AvroSchemaForUseImplicitWhenAvailableRule extends SchemaDerivationRule("use implicit when available") {

    implicit private lazy val AvroSchemaForModule: Type[AvroSchemaFor.type] = Type.of[AvroSchemaFor.type]

    /** See [[AvroDecoderUseImplicitWhenAvailableRule.ignoredImplicits]] for the rationale: avro-derivation depends only
      * on the pure Java `org.apache.avro:avro` library, so no third-party Scala auto-derivation surface needs to be
      * excluded.
      */
    lazy val ignoredImplicits: Seq[UntypedMethod] =
      Method.select[AvroSchemaFor.type].implicitOnly.toUntypedList

    private lazy val ignoredCodecImplicits: Seq[UntypedMethod] =
      (Type.of[AvroEncoder.type].unsortedMethods ++ Type.of[AvroDecoder.type].unsortedMethods).collect {
        case method if method.isImplicit => method.asUntyped
      }

    private def useSchemaOf[A: SchemaForCtx](
        instanceExpr: Expr[AvroSchemaFor[A]]
    ): MIO[Rule.Applicability[Expr[Schema]]] =
      MIO.pure(Rule.matched(Expr.quote {
        Expr.splice(instanceExpr).schema
      }))

    /** The user's `AvroEncoder[A]`, or else `AvroDecoder[A]`, when it is the only one in scope. */
    private def schemaOfCodec[A: SchemaForCtx]: Option[Expr[AvroSchemaFor[A]]] = {
      implicit val EncoderA: Type[AvroEncoder[A]] = Type.Ctor1.of[AvroEncoder].apply[A]
      implicit val DecoderA: Type[AvroDecoder[A]] = Type.Ctor1.of[AvroDecoder].apply[A]
      implicit val SchemaForA: Type[AvroSchemaFor[A]] = SfTypes.AvroSchemaFor[A]
      summonUserInstance[AvroEncoder[A]](ignoredCodecImplicits).toEither.toOption
        .map(_.upcast[AvroSchemaFor[A]])
        .orElse(
          summonUserInstance[AvroDecoder[A]](ignoredCodecImplicits).toEither.toOption.map(_.upcast[AvroSchemaFor[A]])
        )
    }

    /** A user's generic instance (`AvroSchemaFor[Page[A]]`, `AvroEncoder[Page[A]]` or `AvroDecoder[Page[A]]`) that
      * needs instances of type arguments that this derivation derives (`Item` in `Page[Item]`), completed with
      * instances that only carry the derived schemas: only its schema is used. On Scala 2.13 the search above never
      * finds such an instance, as the implicit `derived` is not expanded inside another avro derivation (on Scala 3 it
      * finds it with the nested `derived[Item]`).
      */
    @scala.annotation.nowarn("msg=is never used")
    private def completeUserSchemaInstance[A: SchemaForCtx]: MIO[Option[Expr[AvroSchemaFor[A]]]] = {
      implicit val SchemaForA: Type[AvroSchemaFor[A]] = SfTypes.AvroSchemaFor[A]
      implicit val SchemaT: Type[Schema] = SfTypes.Schema
      implicit val EncoderA: Type[AvroEncoder[A]] = Type.Ctor1.of[AvroEncoder].apply[A]
      implicit val DecoderA: Type[AvroDecoder[A]] = Type.Ctor1.of[AvroDecoder].apply[A]
      val ignored = ignoredImplicits ++ ignoredCodecImplicits
      def schemaOf[B: Type]: MIO[Expr[Schema]] = deriveSchemaRecursively[B](using sfctx.nest[B])
      val schemaFor = new DependencyInstance[AvroSchemaFor] {
        def apply[B: Type]: MIO[Expr[AvroSchemaFor[B]]] = schemaOf[B].map { schema =>
          Expr.quote {
            hearth.kindlings.avroderivation.internal.runtime.AvroDerivationFactories
              .schemaForInstance[B](Expr.splice(schema))
          }
        }
      }
      val encoder = new DependencyInstance[AvroEncoder] {
        def apply[B: Type]: MIO[Expr[AvroEncoder[B]]] = schemaOf[B].map { schema =>
          Expr.quote {
            hearth.kindlings.avroderivation.internal.runtime.AvroDerivationFactories
              .schemaOnlyEncoder[B](Expr.splice(schema))
          }
        }
      }
      val decoder = new DependencyInstance[AvroDecoder] {
        def apply[B: Type]: MIO[Expr[AvroDecoder[B]]] = schemaOf[B].map { schema =>
          Expr.quote {
            hearth.kindlings.avroderivation.internal.runtime.AvroDerivationFactories
              .schemaOnlyDecoder[B](Expr.splice(schema))
          }
        }
      }
      completeUserInstance[AvroSchemaFor, A](SfTypes.AvroSchemaFor, ignored)(schemaFor).flatMap {
        case found @ Some(_) => MIO.pure(found)
        case None            =>
          completeUserInstance[AvroEncoder, A](Type.Ctor1.of[AvroEncoder], ignored)(encoder).flatMap {
            case Some(instance) => MIO.pure(Some(instance.upcast[AvroSchemaFor[A]]))
            case None           =>
              completeUserInstance[AvroDecoder, A](Type.Ctor1.of[AvroDecoder], ignored)(decoder)
                .map(_.map(_.upcast[AvroSchemaFor[A]]))
          }
      }
    }

    def apply[A: SchemaForCtx]: MIO[Rule.Applicability[Expr[Schema]]] =
      Log.info(s"Attempting to use implicit AvroSchemaFor for ${Type[A].prettyPrint}") >> {
        if (sfctx.derivedType.exists(_.Underlying =:= Type[A]))
          MIO.pure(
            Rule.yielded(s"The type ${Type[A].prettyPrint} is the type being derived, skipping implicit search")
          )
        else {
          implicit val SchemaForA: Type[AvroSchemaFor[A]] = SfTypes.AvroSchemaFor[A]
          summonUserInstance[AvroSchemaFor[A]](ignoredImplicits) match {
            case UserInstanceSearch.Found(instanceExpr) =>
              Log.info(s"Found implicit AvroSchemaFor ${instanceExpr.prettyPrint}, using directly") >>
                useSchemaOf[A](instanceExpr)
            case UserInstanceSearch.Crashed(reason) =>
              failOnCrashedUserInstance[AvroSchemaFor[A], Rule.Applicability[Expr[Schema]]](reason)
            case UserInstanceSearch.Ambiguous(reason) =>
              // `AvroEncoder` and `AvroDecoder` are both `AvroSchemaFor`s: with one of each in scope (`derives
              // AvroEncoder, AvroDecoder`, or a user's encoder and decoder) the schema is the one of the encoder (or of the
              // decoder), as these are the instances that encode and decode the value (kubuszok/kindlings#435).
              schemaOfCodec[A] match {
                case Some(instanceExpr) =>
                  Log.info(s"Found implicit encoder/decoder ${instanceExpr.prettyPrint}, using its schema") >>
                    useSchemaOf[A](instanceExpr)
                case None =>
                  failOnAmbiguousUserInstance[AvroSchemaFor[A], Rule.Applicability[Expr[Schema]]](reason)
              }
            case UserInstanceSearch.NotFound(reason) =>
              completeUserSchemaInstance[A].flatMap {
                case Some(instanceExpr) =>
                  Log.info(s"Completed the user's instance ${instanceExpr.prettyPrint}, using its schema") >>
                    useSchemaOf[A](instanceExpr)
                case None =>
                  MIO.pure(
                    Rule.yielded(
                      s"The type ${Type[A].prettyPrint} does not have an implicit AvroSchemaFor instance: $reason"
                    )
                  )
              }
          }
        }
      }
  }
}
