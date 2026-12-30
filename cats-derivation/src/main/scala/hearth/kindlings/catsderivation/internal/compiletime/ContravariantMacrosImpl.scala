package hearth.kindlings.catsderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.fp.instances.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.catsderivation.LogDerivation

/** Contravariant derivation: contramaps over type parameter fields in case classes.
  *
  * Uses free type variables A and B directly in the generated code, relying on Hearth 0.2.0-264+ cross-quotes support
  * for method-level type parameters inside Expr.quote/Expr.splice. Supports Function1[A, R] fields where A is the type
  * parameter (contravariant position).
  */
@CrossMacroBundle
trait ContravariantMacrosImpl extends CatsDerivationTimeout with CatsDerivationErrorSupport with ErasedHktSupport {
  this: MacroCommons & StdExtensions =>

  /** `cats.Contravariant.derived`: an extension of the companion, whose value the derivation does not need. */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveContravariantViaCompanion[F[_]](companion: Expr[cats.Contravariant.type])(implicit
      FCtor: Type.Ctor1[F]
  ): Expr[cats.Contravariant[F]] =
    deriveContravariant[F](FCtor)

  @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
  def deriveContravariant[F[_]](FCtor0: Type.Ctor1[F]): Expr[cats.Contravariant[F]] = {
    // `Type[cats.Contravariant[F]]` built cross-platform from `F`'s constructor (Hearth `Type.CtorK1#apply`).
    val ContravariantFType: Type[cats.Contravariant[F]] = Type.CtorK1.of[cats.Contravariant].apply[F](using FCtor0)
    val macroName = "Contravariant.derived"
    enforceDerivationPolicyOrAbort(ContravariantFType.prettyPrint)
    enforceAccessibleCaseFieldsOfOrAbort(FCtor0)

    implicit val FCtor: Type.Ctor1[F] = FCtor0
    implicit val ContravariantFT: Type[cats.Contravariant[F]] = ContravariantFType

    Log
      .namedScope(s"Deriving Contravariant at: ${Environment.currentPosition.prettyPrint}") {
        orErasedInstance[F, cats.Contravariant[F]](ErasedTC.Contravariant) {
          MIO.scope {
            implicit val IntType: Type[Int] = ContravariantTypes.Int
            implicit val StringType: Type[String] = ContravariantTypes.String

            val ccInt = runSafe(parseCaseClassMIO[F[Int]]("F[Int]")(using FCtor.apply[Int]))
            val ccString = runSafe(parseCaseClassMIO[F[String]]("F[String]")(using FCtor.apply[String]))

            val fieldsInt = ccInt.primaryConstructor.totalParameters.flatten.toList
            val fieldsString = ccString.primaryConstructor.totalParameters.flatten.toList

            val contravariantFields = scala.collection.mutable.Set.empty[String]

            val Function1Ctor2 = Type.Ctor2.of[Function1]

            runSafe {
              fieldsInt
                .zip(fieldsString)
                .traverse { case ((name, pInt), (_, pString)) =>
                  val tInt = pInt.tpe.Underlying
                  val tString = pString.tpe.Underlying
                  if (tInt =:= tString) {
                    // Invariant field — no transformation needed
                    MIO.void
                  } else if (tInt =:= IntType && tString =:= StringType) {
                    failDerivation[Unit](
                      CatsDerivationError.UnsupportedFieldShape(
                        "Contravariant",
                        name,
                        "the field uses the type parameter directly (covariant position) - " +
                          "Contravariant requires the type parameter to appear only in contravariant positions"
                      )
                    )
                  } else {
                    // Nested field — check if it's Function1 with A in contravariant position
                    (Function1Ctor2.unapply(tInt), Function1Ctor2.unapply(tString)) match {
                      case (Some((arg1Int, arg2Int)), Some((arg1String, arg2String))) =>
                        import arg1Int.Underlying as A1Int
                        import arg2Int.Underlying as A2Int
                        import arg1String.Underlying as A1String
                        import arg2String.Underlying as A2String

                        val firstArgChanges = !(A1Int =:= A1String)
                        val secondArgChanges = !(A2Int =:= A2String)

                        if (firstArgChanges && !secondArgChanges) {
                          contravariantFields += name
                          MIO.void
                        } else if (!firstArgChanges && secondArgChanges) {
                          failDerivation[Unit](
                            CatsDerivationError.UnsupportedFieldShape(
                              "Contravariant",
                              name,
                              "the field has the type parameter in covariant position (Function1 return type)"
                            )
                          )
                        } else {
                          failDerivation[Unit](
                            CatsDerivationError.UnsupportedFieldShape(
                              "Contravariant",
                              name,
                              "the field has the type parameter in both positions of Function1"
                            )
                          )
                        }
                      case _ =>
                        failDerivation[Unit](
                          CatsDerivationError.UnsupportedFieldShape(
                            "Contravariant",
                            name,
                            "the field contains a nested type constructor that is not Function1 - " +
                              "only Function1[A, R] fields and invariant fields are currently supported"
                          )
                        )
                    }
                  }
                }
                .void
            }

            val contravariantFieldSet: Set[String] = contravariantFields.toSet

            // Pre-load extensions before entering the quote
            runSafe {
              Environment.loadStandardExtensions().toMIO(allowFailures = false).map(_ => ())
            }

            import hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories
            Expr.quote {
              CatsDerivationFactories.contravariantInstance[F] {
                (fa: F[CatsDerivationFactories.W1], f: CatsDerivationFactories.W2 => CatsDerivationFactories.W1) =>
                  val _ = fa
                  val _ = f
                  Expr.splice {
                    runSafe {
                      deriveContramapBody[F, CatsDerivationFactories.W1, CatsDerivationFactories.W2](
                        FCtor,
                        contravariantFieldSet,
                        Expr.quote(fa),
                        Expr.quote(f)
                      )(
                        Type.of[CatsDerivationFactories.W1],
                        Type.of[CatsDerivationFactories.W2]
                      )
                    }
                  }
              }
            }
          }
        }
      }
      .map(withInstanceScopedVals(_))
      .flatTap(result => Log.info(s"Derived final result: ${result.prettyPrint}"))
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogContravariantDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogContravariantDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.catsderivation.debug.logDerivationForCatsDerivation"
        if (errorLogs.nonEmpty)
          s"Macro derivation failed:\n$errorsRendered\nlogs:\n${hearth.kindlings.derivation.compiletime.DerivationErrorRendering.withoutAnsiCodes(errorLogs)}\n$hint"
        else s"Macro derivation failed:\n$errorsRendered\n$hint"
      }
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def deriveContramapBody[F[_], A, B](
      FCtor: Type.Ctor1[F],
      contravariantFields: Set[String],
      faExpr: Expr[F[A]],
      fExpr: Expr[B => A]
  )(implicit AType: Type[A], BType: Type[B]): MIO[Expr[F[B]]] = {
    implicit val FAType: Type[F[A]] = FCtor.apply[A]
    implicit val FBType: Type[F[B]] = FCtor.apply[B]

    parseCaseClassMIO[F[A]]("F[A]").parTuple(parseCaseClassMIO[F[B]]("F[B]")).flatMap { case (caseClass, caseClassB) =>
      val fields = allCaseFieldValuesAt(caseClass, faExpr).toList
      val fieldsB = caseClassB.primaryConstructor.totalParameters.flatten.toList

      val fieldBTypes: Map[String, Type[Any]] =
        fieldsB.map { case (name, param) => (name, param.tpe.Underlying.asInstanceOf[Type[Any]]) }.toMap

      val mappedFields: List[(String, Expr_??)] = fields.map { case (fieldName, fieldValue) =>
        import fieldValue.Underlying as Field
        val fieldExpr = fieldValue.value.asInstanceOf[Expr[Field]]

        if (contravariantFields.contains(fieldName)) {
          // Use F[B]'s field type — the composed tree produces the correct B-parameterized type at runtime
          val bFieldType = fieldBTypes(fieldName).asInstanceOf[Type[Field]]
          val composed: Expr[Field] =
            mkComposeExpr[Field](fieldExpr.asInstanceOf[Expr[Any]], fExpr.asInstanceOf[Expr[Any]])(bFieldType)
          (fieldName, composed.as_??(bFieldType))
        } else {
          (fieldName, fieldExpr.as_??)
        }
      }

      constructInstanceFree(caseClassB.primaryConstructor, "Constructor", "contramapped result")(mappedFields.toMap)
        .map(constructExpr => constructExpr.value.asInstanceOf[Expr[F[B]]])
    }
  }

  /** Helper method pattern: Field is a regular type parameter here, so cross-quotes can resolve it via the implicit
    * Type[Field] parameter. The internal asInstanceOf to Function1[Any, Any] is a runtime cast needed due to JVM type
    * erasure on Function1 type parameters.
    */
  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def mkComposeExpr[Result](
      fieldExpr: Expr[Any],
      fExpr: Expr[Any]
  )(implicit ResultType: Type[Result]): Expr[Result] =
    Expr.quote {
      Expr
        .splice(fieldExpr)
        .asInstanceOf[Function1[Any, Any]]
        .compose(Expr.splice(fExpr).asInstanceOf[Any => Any])
        .asInstanceOf[Result]
    }

  protected object ContravariantTypes {
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val LogDerivation: Type[hearth.kindlings.catsderivation.LogDerivation] =
      Type.of[hearth.kindlings.catsderivation.LogDerivation]
  }

  def shouldWeLogContravariantDerivation: Boolean = {
    implicit val LogDerivationType: Type[LogDerivation] = ContravariantTypes.LogDerivation
    Expr.summonImplicit[LogDerivation].isDefined || (for {
      data <- Environment.typedSettings.toOption
      cd <- data.get("catsDerivation")
      shouldLog <- cd.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
  }
}
