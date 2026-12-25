package hearth.kindlings.avroderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.data.NonEmptyList
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.avroderivation.internal.runtime.AvroDerivationUtils
import org.apache.avro.generic.GenericRecord

trait AvroDecoderHandleAsEnumRuleImpl {
  this: DecoderMacrosImpl & MacroCommons & StdExtensions & SchemaForMacrosImpl & AnnotationSupport =>

  object AvroDecoderHandleAsEnumRule extends DecoderDerivationRule("handle as enum when possible") {

    def apply[A: DecoderCtx]: MIO[Rule.Applicability[Expr[A]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as an enum") >> {
        Enum.parse[A].toEither match {
          case Right(enumm) =>
            decodeEnumCases[A](enumm).map(Rule.matched)
          case Left(reason) =>
            MIO.pure(Rule.yielded(reason))
        }
      }

    @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
    private def decodeEnumCases[A: DecoderCtx](
        enumm: Enum[A]
    ): MIO[Expr[A]] = {
      implicit val StringT: Type[String] = DecTypes.String
      implicit val AnyT: Type[Any] = DecTypes.Any

      // (in the order which the compiler reports: it only affects the names listed in an error)
      val childrenList = enumm.tpe.directChildrenList.getOrElse(Nil)

      NonEmptyList.fromList(childrenList) match {
        case None =>
          val err = DecoderDerivationError.NoChildrenInSealedTrait(Type[A].prettyPrint)
          Log.error(err.message) >> MIO.fail(err)

        case Some(children) =>
          val allCaseObjects = Type[A].isEnumeration || Type[A].isJavaEnum ||
            children.toList.forall { case (_, child) =>
              SingletonValue.unapply(child.Underlying).isDefined
            }

          if (allCaseObjects) {
            // Pure enum → decode from GenericData.EnumSymbol string
            val knownNames: List[String] = children.toList.map(_._1)
            // the symbol as the schema and the encoder name it (`@avroName`, else the transformed constructor name)
            def symbolOf[C: Type](childName: String): Expr[String] =
              enumSymbolExpr[C](childName, dctx.config, dctx.evaluatedConfig)

            // Build dispatch chain: if name matches → return case object singleton
            children
              .parTraverse { case (childName, child) =>
                import child.Underlying as ChildType
                Log.namedScope(s"Deriving decoder for enum case $childName") {
                  SingletonValue.unapply(Type[ChildType]) match {
                    case Some(sv) =>
                      MIO.pure((symbolOf[ChildType](childName), sv.singletonExpr.asInstanceOf[Expr[A]]))
                    case None =>
                      // Fallback to construct for non-singleton zero-arg case classes
                      CaseClass.parse[ChildType].toOption match {
                        case Some(cc) =>
                          cc.construct[MIO](new CaseClass.ConstructField[MIO] {
                            def apply(field: Parameter): MIO[Expr[field.tpe.Underlying]] = {
                              val err =
                                DecoderDerivationError.EnumChildError(childName, "Unexpected parameter in case object")
                              Log.error(err.message) >> MIO.fail(err)
                            }
                          }).flatMap {
                            case Some(expr) => MIO.pure((symbolOf[ChildType](childName), expr.asInstanceOf[Expr[A]]))
                            case None       =>
                              val err = DecoderDerivationError.EnumChildError(childName, "Cannot construct")
                              Log.error(err.message) >> MIO.fail(err)
                          }
                        case None =>
                          val err = DecoderDerivationError.EnumChildError(childName, "is not parseable as a case class")
                          Log.error(err.message) >> MIO.fail(err)
                      }
                  }
                }
              }
              .map { dispatchers =>
                // The symbol is read once; with the config known at compile time each case's name is a constant.
                ValDefs
                  .createVal[String](
                    Expr.quote(AvroDerivationUtils.decodeEnumSymbol(Expr.splice(dctx.avroValue))),
                    FreshName.FromPrefix("symbol")
                  )
                  .use { symbol =>
                    val errorExpr: Expr[A] = Expr.quote {
                      AvroDerivationUtils.failedToMatchSubtype(Expr.splice(symbol), Expr.splice(Expr(knownNames)))
                    }
                    // One flat `match`, not an `if` nested once per case (Hearth's `MatchCase.matchOnValues`).
                    MatchCase.matchOnValues[String, A](symbol, dispatchers.toList, errorExpr)(using
                      Type.of[String],
                      Expr.StringExprCodec,
                      Type[A]
                    )
                  }
              }
          } else {
            // Mixed sealed trait → dispatch based on record schema name.
            //
            // The record name written by the encoder for each child is derived from the child's own
            // schema via `computeAvroNameExpr`. For a *generic* case (e.g. `Set[Content]`) that name
            // embeds the applied type parameters ("Set__Content"); it also honours @avroName /
            // @avroErasedName / @avroFqnParamNames. We MUST recompute the expected name here with the
            // exact same logic — a plain simple class name ("Set") never matches "Set__Content".
            // Note: the schema record name is NOT passed through `transformConstructorNames` (only
            // enum-of-case-object symbols are), so we don't apply it here either — doing so would
            // reintroduce a mismatch against the encoder. It is passed through `transformTypeNames`: with the config
            // known now the names are the transformed constants; otherwise the derived names (constants) are matched
            // against the record's name mapped back to the derived name it was transformed from (below).
            implicit val avroNameT: Type[hearth.kindlings.avroderivation.annotations.avroName] = SfTypes.AvroName
            children
              .parTraverse { case (childName, child) =>
                import child.Underlying as ChildType
                implicit val childSchemaCtx: SchemaForCtx[ChildType] =
                  SchemaForCtx.from[ChildType](
                    dctx.config,
                    derivedType = dctx.derivedType,
                    evaluatedConfig = dctx.evaluatedConfig,
                    instanceRoot = dctx.instanceRoot
                  )
                // (name to match, derived name to map the record's name back to)
                val (matchNameExpr, untransformed): (Expr[String], Option[String]) =
                  if (dctx.evaluatedConfig.isDefined || childSchemaCtx.isInstanceRoot[ChildType])
                    (computeAvroNameExpr[ChildType], None)
                  else
                    getTypeAnnotationStringArg[hearth.kindlings.avroderivation.annotations.avroName, ChildType](
                      "name"
                    ) match {
                      case Some(explicitName) => (Expr(explicitName), None)
                      case None               =>
                        derivedAvroName[ChildType] match {
                          case Right(derivedName) => (Expr(derivedName), Some(derivedName))
                          case Left(_)            => (computeAvroNameExpr[ChildType], None)
                        }
                    }
                Log.namedScope(s"Deriving decoder for enum case $childName: ${Type[ChildType].prettyPrint}") {
                  deriveDecoderRecursively[ChildType](using dctx.nest[ChildType](dctx.avroValue)).flatMap {
                    decodedExpr =>
                      dctx.getHelper[ChildType].map { helperOpt =>
                        val thenExpr: Expr[A] = helperOpt match {
                          case Some(helper) =>
                            Expr.quote(Expr.splice(helper(dctx.avroValue, dctx.config)).asInstanceOf[A])
                          case None => Expr.quote(Expr.splice(decodedExpr).asInstanceOf[A])
                        }
                        (matchNameExpr, thenExpr, untransformed)
                      }
                  }
                }
              }
              .map { dispatchersWithNames =>
                val dispatchers = dispatchersWithNames.toList.map { case (name, thenExpr, _) => (name, thenExpr) }
                val derivedNames = dispatchersWithNames.toList.flatMap(_._3)
                val knownNamesExpr: Expr[List[String]] = listOf[String](dispatchers.map(_._1))
                val recordNameExpr: Expr[String] =
                  if (derivedNames.isEmpty)
                    Expr.quote(Expr.splice(dctx.avroValue).asInstanceOf[GenericRecord].getSchema.getName)
                  else
                    Expr.quote {
                      val name = Expr.splice(dctx.avroValue).asInstanceOf[GenericRecord].getSchema.getName
                      if (AvroDerivationUtils.hasTypeNameTransform(Expr.splice(dctx.config)))
                        AvroDerivationUtils.originalTypeName(
                          Expr.splice(dctx.config),
                          name,
                          Expr.splice(Expr(derivedNames.mkString("\u0000")))
                        )
                      else name
                    }
                // The record name is read once, and one flat `match` dispatches on it (Hearth's `MatchCase.matchOnValues`).
                ValDefs
                  .createVal[String](recordNameExpr, FreshName.FromPrefix("recordName"))
                  .use { recordName =>
                    val errorExpr: Expr[A] = Expr.quote {
                      AvroDerivationUtils.failedToMatchSubtype(Expr.splice(recordName), Expr.splice(knownNamesExpr))
                    }
                    MatchCase.matchOnValues[String, A](recordName, dispatchers, errorExpr)(using
                      Type.of[String],
                      Expr.StringExprCodec,
                      Type[A]
                    )
                  }
              }
          }
      }
    }
  }
}
