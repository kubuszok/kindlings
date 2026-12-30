package hearth.kindlings.catsderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.fp.instances.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.catsderivation.LogDerivation

/** Invariant derivation: imaps over type parameter fields in case classes.
  *
  * Uses free type variables A and B directly in the generated code, relying on Hearth 0.2.0-264+ cross-quotes support
  * for method-level type parameters inside Expr.quote/Expr.splice. Supports direct A fields (covariant), Function1[A,
  * R] fields (contravariant), Function1[R, A] fields (covariant), and Function1[A, A] fields (both).
  */
@CrossMacroBundle
trait InvariantMacrosImpl extends CatsDerivationTimeout with CatsDerivationErrorSupport with ErasedHktSupport {
  this: MacroCommons & StdExtensions =>

  /** `cats.Invariant.derived`: an extension of the companion, whose value the derivation does not need. */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveInvariantViaCompanion[F[_]](companion: Expr[cats.Invariant.type])(implicit
      FCtor: Type.Ctor1[F]
  ): Expr[cats.Invariant[F]] =
    deriveInvariant[F](FCtor)

  @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
  def deriveInvariant[F[_]](FCtor0: Type.Ctor1[F]): Expr[cats.Invariant[F]] = {
    // `Type[cats.Invariant[F]]` built cross-platform from `F`'s constructor (Hearth `Type.CtorK1#apply`).
    val InvariantFType: Type[cats.Invariant[F]] = Type.CtorK1.of[cats.Invariant].apply[F](using FCtor0)
    val macroName = "Invariant.derived"
    enforceDerivationPolicyOrAbort(InvariantFType.prettyPrint)
    enforceAccessibleCaseFieldsOfOrAbort(FCtor0)

    implicit val FCtor: Type.Ctor1[F] = FCtor0
    implicit val InvariantFT: Type[cats.Invariant[F]] = InvariantFType

    Log
      .namedScope(s"Deriving Invariant at: ${Environment.currentPosition.prettyPrint}") {
        orErasedInstance[F, cats.Invariant[F]](ErasedTC.Invariant) {
          MIO.scope {
            implicit val IntType: Type[Int] = InvariantTypes.Int
            implicit val StringType: Type[String] = InvariantTypes.String

            val ccInt = runSafe(parseCaseClassMIO[F[Int]]("F[Int]")(using FCtor.apply[Int]))
            val ccString = runSafe(parseCaseClassMIO[F[String]]("F[String]")(using FCtor.apply[String]))

            val fieldsInt = ccInt.primaryConstructor.totalParameters.flatten.toList
            val fieldsString = ccString.primaryConstructor.totalParameters.flatten.toList

            // Field classification using string tags
            val fieldKinds = scala.collection.mutable.Map.empty[String, String]

            val Function1Ctor2 = Type.Ctor2.of[Function1]

            runSafe {
              fieldsInt
                .zip(fieldsString)
                .traverse { case ((name, pInt), (_, pString)) =>
                  val tInt = pInt.tpe.Underlying
                  val tString = pString.tpe.Underlying
                  if (tInt =:= tString) {
                    fieldKinds(name) = "invariant"
                    MIO.void
                  } else if (tInt =:= IntType && tString =:= StringType) {
                    fieldKinds(name) = "direct"
                    MIO.void
                  } else {
                    (Function1Ctor2.unapply(tInt), Function1Ctor2.unapply(tString)) match {
                      case (Some((arg1Int, arg2Int)), Some((arg1String, arg2String))) =>
                        import arg1Int.Underlying as A1Int
                        import arg2Int.Underlying as A2Int
                        import arg1String.Underlying as A1String
                        import arg2String.Underlying as A2String

                        val firstArgChanges = !(A1Int =:= A1String)
                        val secondArgChanges = !(A2Int =:= A2String)

                        if (firstArgChanges && !secondArgChanges) {
                          fieldKinds(name) = "fn1Contra"
                          MIO.void
                        } else if (!firstArgChanges && secondArgChanges) {
                          fieldKinds(name) = "fn1Covar"
                          MIO.void
                        } else if (firstArgChanges && secondArgChanges) {
                          fieldKinds(name) = "fn1Both"
                          MIO.void
                        } else {
                          failDerivation[Unit](
                            CatsDerivationError.UnsupportedFieldShape(
                              "Invariant",
                              name,
                              "the field has inconsistent Function1 decomposition"
                            )
                          )
                        }
                      case _ =>
                        failDerivation[Unit](
                          CatsDerivationError.UnsupportedFieldShape(
                            "Invariant",
                            name,
                            "the field contains a nested type constructor that is not Function1 - " +
                              "only direct A fields, Function1[A, R] fields, and invariant fields are currently supported"
                          )
                        )
                    }
                  }
                }
                .void
            }

            val fieldKindsMap: Map[String, String] = fieldKinds.toMap

            // Pre-load extensions before entering the quote
            runSafe {
              Environment.loadStandardExtensions().toMIO(allowFailures = false).map(_ => ())
            }

            import hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories
            Expr.quote {
              CatsDerivationFactories.invariantInstance[F] {
                (
                    fa: F[CatsDerivationFactories.W1],
                    f: CatsDerivationFactories.W1 => CatsDerivationFactories.W2,
                    g: CatsDerivationFactories.W2 => CatsDerivationFactories.W1
                ) =>
                  val _ = fa
                  val _ = f
                  val _ = g
                  Expr.splice {
                    runSafe {
                      deriveImapBody[F, CatsDerivationFactories.W1, CatsDerivationFactories.W2](
                        FCtor,
                        fieldKindsMap,
                        Expr.quote(fa),
                        Expr.quote(f),
                        Expr.quote(g)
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
        infoRendering = if (shouldWeLogInvariantDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogInvariantDerivation) RenderFrom(Log.Level.Info) else DontRender,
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
  private def deriveImapBody[F[_], A, B](
      FCtor: Type.Ctor1[F],
      fieldKinds: Map[String, String],
      faExpr: Expr[F[A]],
      fExpr: Expr[A => B],
      gExpr: Expr[B => A]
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

        fieldKinds.getOrElse(fieldName, "invariant") match {
          case "direct" =>
            val mapped: Expr[B] = Expr.quote(Expr.splice(fExpr)(Expr.splice(fieldExpr.asInstanceOf[Expr[A]])))
            (fieldName, mapped.as_??)
          case "fn1Contra" =>
            val bFieldType = fieldBTypes(fieldName).asInstanceOf[Type[Field]]
            val composed: Expr[Field] =
              mkComposeExpr[Field](fieldExpr.asInstanceOf[Expr[Any]], gExpr.asInstanceOf[Expr[Any]])(bFieldType)
            (fieldName, composed.as_??(bFieldType))
          case "fn1Covar" =>
            val bFieldType = fieldBTypes(fieldName).asInstanceOf[Type[Field]]
            val composed: Expr[Field] =
              mkAndThenExpr[Field](fieldExpr.asInstanceOf[Expr[Any]], fExpr.asInstanceOf[Expr[Any]])(bFieldType)
            (fieldName, composed.as_??(bFieldType))
          case "fn1Both" =>
            val bFieldType = fieldBTypes(fieldName).asInstanceOf[Type[Field]]
            val composed: Expr[Field] = mkComposeAndThenExpr[Field](
              fieldExpr.asInstanceOf[Expr[Any]],
              fExpr.asInstanceOf[Expr[Any]],
              gExpr.asInstanceOf[Expr[Any]]
            )(bFieldType)
            (fieldName, composed.as_??(bFieldType))
          case _ =>
            (fieldName, fieldExpr.as_??)
        }
      }

      constructInstanceFree(caseClassB.primaryConstructor, "Constructor", "imapped result")(mappedFields.toMap)
        .map(constructExpr => constructExpr.value.asInstanceOf[Expr[F[B]]])
    }
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def mkComposeExpr[Result](
      fieldExpr: Expr[Any],
      gExpr: Expr[Any]
  )(implicit ResultType: Type[Result]): Expr[Result] =
    Expr.quote {
      Expr
        .splice(fieldExpr)
        .asInstanceOf[Function1[Any, Any]]
        .compose(Expr.splice(gExpr).asInstanceOf[Any => Any])
        .asInstanceOf[Result]
    }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def mkAndThenExpr[Result](
      fieldExpr: Expr[Any],
      fExpr: Expr[Any]
  )(implicit ResultType: Type[Result]): Expr[Result] =
    Expr.quote {
      Expr
        .splice(fieldExpr)
        .asInstanceOf[Function1[Any, Any]]
        .andThen(Expr.splice(fExpr).asInstanceOf[Any => Any])
        .asInstanceOf[Result]
    }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def mkComposeAndThenExpr[Result](
      fieldExpr: Expr[Any],
      fExpr: Expr[Any],
      gExpr: Expr[Any]
  )(implicit ResultType: Type[Result]): Expr[Result] =
    Expr.quote {
      Expr
        .splice(fieldExpr)
        .asInstanceOf[Function1[Any, Any]]
        .compose(Expr.splice(gExpr).asInstanceOf[Any => Any])
        .andThen(Expr.splice(fExpr).asInstanceOf[Any => Any])
        .asInstanceOf[Result]
    }

  protected object InvariantTypes {
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val LogDerivation: Type[hearth.kindlings.catsderivation.LogDerivation] =
      Type.of[hearth.kindlings.catsderivation.LogDerivation]
  }

  def shouldWeLogInvariantDerivation: Boolean = {
    implicit val LogDerivationType: Type[LogDerivation] = InvariantTypes.LogDerivation
    Expr.summonImplicit[LogDerivation].isDefined || (for {
      data <- Environment.typedSettings.toOption
      cd <- data.get("catsDerivation")
      shouldLog <- cd.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
  }
}
