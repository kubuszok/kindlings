package hearth.kindlings.avroderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.data.NonEmptyList
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.avroderivation.annotations.{
  avroFixed,
  avroNamespace,
  avroScalePrecision,
  fieldName,
  transientField
}
import hearth.kindlings.avroderivation.{AvroDecoder, AvroEncoder, AvroSchemaFor}
import hearth.kindlings.avroderivation.internal.runtime.AvroDerivationUtils
import org.apache.avro.Schema
import org.apache.avro.generic.GenericData

trait AvroEncoderHandleAsCaseClassRuleImpl {
  this: EncoderMacrosImpl & MacroCommons & StdExtensions & SchemaForMacrosImpl & AnnotationSupport =>

  private def cachedSchemaForEncode[A: Type](implicit ctx: EncoderCtx[A]): MIO[Expr[Schema]] =
    cachedEncodeSchema[A]

  @scala.annotation.nowarn("msg=is never used")
  private def inlineBuiltInAvroEncode[Field: Type](value: Expr[Field])(implicit AnyT: Type[Any]): Option[Expr[Any]] =
    if (Type[Field] =:= Type.of[Boolean]) Some(Expr.quote(Expr.splice(value).asInstanceOf[Any]))
    else if (Type[Field] =:= Type.of[Int]) Some(Expr.quote(Expr.splice(value).asInstanceOf[Any]))
    else if (Type[Field] =:= Type.of[Long]) Some(Expr.quote(Expr.splice(value).asInstanceOf[Any]))
    else if (Type[Field] =:= Type.of[Float]) Some(Expr.quote(Expr.splice(value).asInstanceOf[Any]))
    else if (Type[Field] =:= Type.of[Double]) Some(Expr.quote(Expr.splice(value).asInstanceOf[Any]))
    else if (Type[Field] =:= Type.of[String]) Some(Expr.quote(Expr.splice(value).asInstanceOf[Any]))
    else None

  object AvroEncoderHandleAsCaseClassRule extends EncoderDerivationRule("handle as case class when possible") {

    private lazy val ignoredSchemaImplicits: Seq[UntypedMethod] =
      (Type.of[AvroSchemaFor.type].unsortedMethods ++ Type.of[AvroEncoder.type].unsortedMethods ++
        Type.of[AvroDecoder.type].unsortedMethods).collect {
        case method if method.isImplicit => method.asUntyped
      }

    /** The user's `AvroSchemaFor[A]` (or `AvroDecoder[A]`) of a nested case class with no `AvroEncoder[A]`: the
      * parent's schema declares it for the field, so the record is built against it, its fields put by name
      * (kubuszok/kindlings#436). Not for the type being derived, whose own schema is derived.
      */
    private def userSchemaOf[A: EncoderCtx]: Option[Expr[AvroSchemaFor[A]]] =
      if (ectx.derivedType.exists(_.Underlying =:= Type[A])) None
      else {
        implicit val SchemaForA: Type[AvroSchemaFor[A]] = SfTypes.AvroSchemaFor[A]
        summonUserInstance[AvroSchemaFor[A]](ignoredSchemaImplicits).toEither.toOption
      }

    def apply[A: EncoderCtx]: MIO[Rule.Applicability[Expr[Any]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as a case class") >> {
        CaseClass.parse[A].toEither match {
          case Right(caseClass) =>
            encodeCaseClassFields[A](caseClass).map(Rule.matched)

          case Left(reason) =>
            MIO.pure(Rule.yielded(reason))
        }
      }

    @scala.annotation.nowarn("msg=is never used")
    private def encodeCaseClassFields[A: EncoderCtx](
        caseClass: CaseClass[A]
    ): MIO[Expr[Any]] = {
      implicit val transientFieldT: Type[transientField] = EncTypes.TransientField

      val accessibleFields = allCaseFieldValuesAt(caseClass, ectx.value)

      // Singletons (case objects, parameterless enum cases) have no primary constructor.
      // Only access primaryConstructor when there are actual fields to process.
      val isSingleton = accessibleFields.isEmpty && SingletonValue.unapply(Type[A]).isDefined
      val paramsByName: Map[String, Parameter] =
        if (isSingleton) Map.empty else caseClass.primaryConstructor.totalParameters.flatten.toMap

      val allFields: List[(String, Expr_??)] = accessibleFields.toList

      // Validate: @transientField on fields without defaults is a compile error
      paramsByName.collectFirst {
        case (name, param) if hasAnnotationType[transientField](param) && transientFieldHasNoFallback(param) => name
      } match {
        case Some(name) =>
          val err = EncoderDerivationError.TransientFieldMissingDefault(name, Type[A].prettyPrint)
          Log.error(err.message) >> MIO.fail(err)
        case None =>
          // @avroField members: computed fields, read from the instance, after the constructor's fields (as in the
          // schema)
          val computedFields: Either[String, List[(String, Expr_??)]] =
            (if (isSingleton) Right(Nil) else computedFieldsOf(caseClass)).flatMap { fields =>
              fields.foldLeft[Either[String, List[(String, Expr_??)]]](Right(Nil)) {
                case (Right(acc), field) =>
                  inaccessibleMemberReason[A](field.method, "computed field") match {
                    case Some(reason) => Left(s"Cannot derive the instance: $reason")
                    case None         =>
                      field.method
                        .fold(
                          onInstance = _ => ectx.value.as_??,
                          onTypes = _ => Map.empty,
                          onValues = _ => Map.empty
                        )
                        .left
                        .map(error => s"@avroField `${field.name}` of ${Type[A].prettyPrint} cannot be read: $error")
                        .map(value => acc :+ (field.name -> value))
                  }
                case (error, _) => error
              }
            }
          val nonTransientFields = allFields.filter { case (name, _) =>
            paramsByName.get(name).forall(p => !hasAnnotationType[transientField](p))
          }
          computedFields match {
            case Left(reason) =>
              val err = EncoderDerivationError.InvalidComputedField(reason)
              Log.error(err.message) >> MIO.fail(err)
            case Right(computed) => encodeFields[A](nonTransientFields ++ computed, paramsByName)
          }
      }
    }

    @scala.annotation.nowarn("msg=is never used")
    private def encodeFields[A: EncoderCtx](
        nonTransientFields: List[(String, Expr_??)],
        paramsByName: Map[String, Parameter]
    ): MIO[Expr[Any]] = {
      implicit val AnyT: Type[Any] = EncTypes.Any
      implicit val StringT: Type[String] = EncTypes.String
      implicit val SchemaT: Type[Schema] = EncTypes.Schema
      implicit val avroFixedT: Type[avroFixed] = EncTypes.AvroFixed
      implicit val avroScalePrecisionT: Type[avroScalePrecision] = SfTypes.AvroScalePrecision
      implicit val avroNamespaceT: Type[avroNamespace] = SfTypes.AvroNamespace
      NonEmptyList.fromList(nonTransientFields) match {
        case Some(fields) =>
          fields
            .parTraverse { case (fName, fieldValue) =>
              import fieldValue.{Underlying as Field, value as fieldExpr}
              val param = paramsByName.get(fName)
              val avroFixedSize = param.flatMap(p => getAnnotationIntArg[avroFixed](p, "size"))
              val decimalOverride = param.flatMap(p => getScalePrecision(p))
              Log.namedScope(s"Encoding field $fName: ${Type[Field].prettyPrint}") {
                val encodeMIO: MIO[Expr[Any]] = (avroFixedSize, decimalOverride) match {
                  case (Some(size), _) if Type[Field] =:= Type.of[String] =>
                    MIO.pure(Expr.quote {
                      AvroDerivationUtils.wrapStringAsFixed(
                        Expr.splice(fieldExpr).asInstanceOf[String],
                        Expr.splice(Expr(size))
                      ): Any
                    })
                  case (Some(size), _) =>
                    MIO.pure(Expr.quote {
                      AvroDerivationUtils.wrapByteArrayAsFixed(
                        Expr.splice(fieldExpr).asInstanceOf[Array[Byte]],
                        Expr.splice(Expr(size))
                      ): Any
                    })
                  case (_, Some(ScalePrecision(precision, scale, roundingMode))) =>
                    MIO.pure(
                      encodeDecimalExpr(
                        Expr.quote(Expr.splice(fieldExpr).asInstanceOf[BigDecimal]),
                        precision,
                        scale,
                        ectx.config,
                        ectx.evaluatedConfig,
                        roundingMode
                      )
                    )
                  case _ =>
                    inlineBuiltInAvroEncode[Field](fieldExpr) match {
                      case Some(enc) => MIO.pure(enc)
                      case None      => deriveEncoderRecursively[Field](using ectx.nest(fieldExpr))
                    }
                }
                encodeMIO.map { fieldEncoded =>
                  // the named types of a field with @avroNamespace live in that namespace in the record's schema
                  val movedToNamespace =
                    avroFixedSize.isEmpty && param
                      .exists(p => getAnnotationStringArg[avroNamespace](p, "namespace").isDefined)
                  (fName, fieldEncoded, movedToNamespace)
                }
              }
            }
            .flatMap { fieldPairs =>
              val fieldPutExprs: List[(Int, Expr[Any], Boolean)] =
                fieldPairs.toList.zipWithIndex.map { case ((_, fieldEncoded, movedToNamespace), idx) =>
                  (idx, fieldEncoded, movedToNamespace)
                }

              cachedSchemaForEncode[A].map { schemaExpr =>
                userSchemaOf[A] match {
                  case Some(userSchemaFor) =>
                    val recordPuts: (Expr[GenericData.Record], Expr[Schema]) => Expr[Unit] = {
                      (recordExpr, structural) =>
                        fieldPutExprs.foldLeft(Expr.quote(()): Expr[Unit]) { case (acc, (idx, fieldEncoded, _)) =>
                          Expr.quote {
                            Expr.splice(acc)
                            AvroDerivationUtils.putByName(
                              Expr.splice(recordExpr),
                              Expr.splice(structural),
                              Expr.splice(Expr(idx)),
                              Expr.splice(fieldEncoded)
                            )
                          }
                        }
                    }
                    Expr.quote {
                      val structural = Expr.splice(schemaExpr)
                      val record = new GenericData.Record(Expr.splice(userSchemaFor).schema)
                      Expr.splice(recordPuts(Expr.quote(record), Expr.quote(structural)))
                      record: Any
                    }
                  case None =>
                    val recordPuts: Expr[GenericData.Record] => Expr[Unit] = { recordExpr =>
                      fieldPutExprs.foldLeft(Expr.quote(()): Expr[Unit]) {
                        case (acc, (idx, fieldEncoded, false)) =>
                          Expr.quote {
                            Expr.splice(acc)
                            Expr.splice(recordExpr).put(Expr.splice(Expr(idx)), Expr.splice(fieldEncoded))
                          }
                        case (acc, (idx, fieldEncoded, true)) =>
                          Expr.quote {
                            Expr.splice(acc)
                            Expr
                              .splice(recordExpr)
                              .put(
                                Expr.splice(Expr(idx)),
                                AvroDerivationUtils.rebindToSchema(
                                  Expr.splice(fieldEncoded),
                                  Expr.splice(recordExpr).getSchema.getFields.get(Expr.splice(Expr(idx))).schema
                                )
                              )
                          }
                      }
                    }
                    Expr.quote {
                      val record = new GenericData.Record(Expr.splice(schemaExpr))
                      Expr.splice(recordPuts(Expr.quote(record)))
                      record: Any
                    }
                }
              }
            }
        case None =>
          cachedSchemaForEncode[A].map { schemaExpr =>
            Expr.quote {
              val record = new GenericData.Record(Expr.splice(schemaExpr))
              record: Any
            }
          }
      }
    }
  }
}
