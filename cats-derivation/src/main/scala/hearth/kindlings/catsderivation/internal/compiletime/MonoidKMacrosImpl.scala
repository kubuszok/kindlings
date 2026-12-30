package hearth.kindlings.catsderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.fp.instances.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.catsderivation.LogDerivation

/** MonoidK derivation: combines EmptyK + SemigroupK by summoning Monoid for each field type in F[Any]. */
@CrossMacroBundle
trait MonoidKMacrosImpl
    extends CatsDerivationTimeout
    with CatsDerivationErrorSupport
    with KernelFromKSupport
    with ErasedHktSupport {
  this: MacroCommons & StdExtensions =>

  /** `cats.MonoidK.derived`: an extension of the companion, whose value the derivation does not need. */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveMonoidKViaCompanion[F[_]](companion: Expr[cats.MonoidK.type])(implicit
      FCtor: Type.Ctor1[F]
  ): Expr[cats.MonoidK[F]] =
    deriveMonoidK[F](FCtor)

  @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
  def deriveMonoidK[F[_]](FCtor0: Type.Ctor1[F]): Expr[cats.MonoidK[F]] = {
    // `Type[cats.MonoidK[F]]` built cross-platform from `F`'s constructor (Hearth `Type.CtorK1#apply`).
    val MonoidKFType: Type[cats.MonoidK[F]] = Type.CtorK1.of[cats.MonoidK].apply[F](using FCtor0)
    val macroName = "MonoidK.derived"
    enforceDerivationPolicyOrAbort(MonoidKFType.prettyPrint)
    enforceAccessibleCaseFieldsOfOrAbort(FCtor0)

    implicit val FCtor: Type.Ctor1[F] = FCtor0
    implicit val MonoidKFT: Type[cats.MonoidK[F]] = MonoidKFType
    implicit val AnyType: Type[Any] = MonoidKTypes.Any
    implicit val FAnyType: Type[F[Any]] = FCtor.apply[Any]

    Log
      .namedScope(s"Deriving MonoidK at: ${Environment.currentPosition.prettyPrint}") {
        orErasedInstance[F, cats.MonoidK[F]](ErasedTC.MonoidK, specialisedApplies = fieldsAreConstantOrApplied[F]) {
          CaseClass.parse[F[Any]].toEither match {
            case Right(caseClass) =>
              MIO.scope {
                // Load standard extensions exactly once for this derivation, before deriving
                // either the empty or the combineK body (issue kubuszok/kindlings#65).
                val _ = runSafe {
                  Environment.loadStandardExtensions().toMIO(allowFailures = false)
                }

                val doEmpty: Expr[F[Any]] = runSafe {
                  deriveMonoidKEmptyBody[F](caseClass)
                }

                val doCombineK: (Expr[F[Any]], Expr[F[Any]]) => Expr[F[Any]] = (xExpr, yExpr) =>
                  runSafe {
                    deriveMonoidKCombineBody[F](caseClass, xExpr, yExpr)
                  }

                import hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories
                Expr.quote {
                  CatsDerivationFactories.monoidKInstance[F](
                    emptyKFn = { () =>
                      Expr.splice(doEmpty).asInstanceOf[F[CatsDerivationFactories.W1]]
                    },
                    combineKFn = { (x: F[CatsDerivationFactories.W1], y: F[CatsDerivationFactories.W1]) =>
                      val anyX: F[Any] = x.asInstanceOf[F[Any]]
                      val anyY: F[Any] = y.asInstanceOf[F[Any]]
                      val _ = anyX
                      val _ = anyY
                      Expr
                        .splice(doCombineK(Expr.quote(anyX), Expr.quote(anyY)))
                        .asInstanceOf[F[CatsDerivationFactories.W1]]
                    }
                  )
                }
              }
            case Left(reason) =>
              failDerivation(
                CatsDerivationError.CannotParseCaseClass(
                  Type[F[Any]].prettyPrint,
                  s"$reason. $macroName can only be derived for case classes."
                )
              )
          }
        }
      }
      .map(withInstanceScopedVals(_))
      .flatTap(result => Log.info(s"Derived final result: ${result.prettyPrint}"))
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogMonoidKDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogMonoidKDerivation) RenderFrom(Log.Level.Info) else DontRender,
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
  private def deriveMonoidKEmptyBody[F[_]](
      caseClass: CaseClass[F[Any]]
  )(implicit FCtor: Type.Ctor1[F], FAnyType: Type[F[Any]], AnyType: Type[Any]): MIO[Expr[F[Any]]] = {
    val fields = caseClass.primaryConstructor.totalParameters.flatten.toList

    val fieldExprsMIO: MIO[List[(String, Expr_??)]] = fields.traverse { case (fieldName, param) =>
      import param.tpe.Underlying as Field

      monoidFromMonoidK[Field]
        .map(Right(_))
        .getOrElse(MonoidKTypes.Monoid[Field].summonExprIgnoring().toEither)
        .map(instanceScoped(_)(using MonoidKTypes.Monoid[Field])) match {
        case Right(monoidExpr) =>
          val value: Expr[Field] = Expr.quote(Expr.splice(monoidExpr).empty)
          MIO.pure((fieldName, value.as_??))
        case Left(reason) =>
          failDerivation(
            CatsDerivationError.MissingInstanceForField(
              "Monoid",
              fieldName,
              Type[F[Any]].prettyPrint,
              Some(s"${Field.prettyPrint}: $reason")
            )
          )
      }
    }

    fieldExprsMIO.flatMap { fieldExprs =>
      constructInstanceFree(caseClass.primaryConstructor, "Constructor", "empty result")(fieldExprs.toMap)
        .map(constructExpr => constructExpr.value.asInstanceOf[Expr[F[Any]]])
    }
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def deriveMonoidKCombineBody[F[_]](
      caseClass: CaseClass[F[Any]],
      xExpr: Expr[F[Any]],
      yExpr: Expr[F[Any]]
  )(implicit FCtor: Type.Ctor1[F], FAnyType: Type[F[Any]], AnyType: Type[Any]): MIO[Expr[F[Any]]] = {
    val fieldsX = allCaseFieldValuesAt(caseClass, xExpr).toList
    val fieldsY = allCaseFieldValuesAt(caseClass, yExpr).toList

    val combinedFieldsMIO: MIO[List[(String, Expr_??)]] =
      fieldsX.zip(fieldsY).traverse { case ((fieldName, fieldValueX), (_, fieldValueY)) =>
        import fieldValueX.Underlying as Field
        val fx = fieldValueX.value.asInstanceOf[Expr[Field]]
        val fy = fieldValueY.value.asInstanceOf[Expr[Field]]

        monoidFromMonoidK[Field]
          .map(monoid => Right(monoid.asInstanceOf[Expr[cats.kernel.Semigroup[Field]]]))
          .getOrElse(MonoidKTypes.Semigroup[Field].summonExprIgnoring().toEither)
          .map(instanceScoped(_)(using MonoidKTypes.Semigroup[Field])) match {
          case Right(sgExpr) =>
            val combined: Expr[Field] = Expr.quote(Expr.splice(sgExpr).combine(Expr.splice(fx), Expr.splice(fy)))
            MIO.pure((fieldName, combined.as_??))
          case Left(reason) =>
            failDerivation(
              CatsDerivationError.MissingInstanceForField(
                "Semigroup",
                fieldName,
                Type[F[Any]].prettyPrint,
                Some(s"${Field.prettyPrint}: $reason")
              )
            )
        }
      }

    combinedFieldsMIO.flatMap { combinedFields =>
      constructInstanceFree(caseClass.primaryConstructor, "Constructor", "combined result")(combinedFields.toMap)
        .map(constructExpr => constructExpr.value.asInstanceOf[Expr[F[Any]]])
    }
  }

  protected object MonoidKTypes {
    val Any: Type.Lazy[Any] = Type.Lazy(Type.of[Any])
    def Monoid: Type.Ctor1[cats.kernel.Monoid] = Type.Ctor1.of[cats.kernel.Monoid]
    def Semigroup: Type.Ctor1[cats.kernel.Semigroup] = Type.Ctor1.of[cats.kernel.Semigroup]
    val LogDerivation: Type[hearth.kindlings.catsderivation.LogDerivation] =
      Type.of[hearth.kindlings.catsderivation.LogDerivation]
  }

  def shouldWeLogMonoidKDerivation: Boolean = {
    implicit val LogDerivationType: Type[LogDerivation] = MonoidKTypes.LogDerivation
    Expr.summonImplicit[LogDerivation].isDefined || (for {
      data <- Environment.typedSettings.toOption
      cd <- data.get("catsDerivation")
      shouldLog <- cd.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
  }
}
