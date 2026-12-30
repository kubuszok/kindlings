package hearth.kindlings.catsderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.fp.instances.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.catsderivation.LogDerivation

/** Apply derivation: Functor map + ap (apply function fields to value fields).
  *
  * Uses free type variables A and B directly in the generated code for map, relying on Hearth 0.2.0-264+ cross-quotes
  * support for method-level type parameters inside Expr.quote/Expr.splice. For ap, uses an erased approach since both
  * ff: F[A => B] and fa: F[A] must be treated as F[Any] for field extraction.
  */
@CrossMacroBundle
trait ApplyMacrosImpl extends CatsDerivationTimeout with CatsDerivationErrorSupport with WrappedFieldsSupport {
  this: MacroCommons & StdExtensions =>

  /** `cats.Apply.derived`: an extension of the companion, whose value the derivation does not need. */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveApplyViaCompanion[F[_]](companion: Expr[cats.Apply.type])(implicit
      FCtor: Type.Ctor1[F]
  ): Expr[cats.Apply[F]] =
    deriveApply[F](FCtor)

  @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
  def deriveApply[F[_]](FCtor0: Type.Ctor1[F]): Expr[cats.Apply[F]] = {
    // `Type[cats.Apply[F]]` built cross-platform from `F`'s constructor (Hearth `Type.CtorK1#apply`).
    val ApplyFType: Type[cats.Apply[F]] = Type.CtorK1.of[cats.Apply].apply[F](using FCtor0)
    val macroName = "Apply.derived"
    enforceDerivationPolicyOrAbort(ApplyFType.prettyPrint)
    enforceAccessibleCaseFieldsOfOrAbort(FCtor0)
    // Fields wrapping the type parameter (`List[A]`, `Option[F[A]]`, ...): built field by field, like kittens.
    if (hasWrappedFields[F](using FCtor0))
      return runWrappedFieldsDerivation[F, cats.Apply[F]](WrappedTC.Apply, "Apply.derived")(using ApplyFType, FCtor0)

    implicit val FCtor: Type.Ctor1[F] = FCtor0
    implicit val ApplyFT: Type[cats.Apply[F]] = ApplyFType

    Log
      .namedScope(s"Deriving Apply at: ${Environment.currentPosition.prettyPrint}") {
        orErasedInstance[F, cats.Apply[F]](ErasedTC.Apply) {
          MIO.scope {
            implicit val IntType: Type[Int] = ApplyTypes.Int
            implicit val StringType: Type[String] = ApplyTypes.String

            val ccInt = runSafe(parseCaseClassMIO[F[Int]]("F[Int]")(using FCtor.apply[Int]))
            val ccString = runSafe(parseCaseClassMIO[F[String]]("F[String]")(using FCtor.apply[String]))

            val fieldsInt = ccInt.primaryConstructor.totalParameters.flatten.toList
            val fieldsString = ccString.primaryConstructor.totalParameters.flatten.toList

            val directFields = scala.collection.mutable.Set.empty[String]
            val nestedFields = scala.collection.mutable.ListBuffer.empty[String]

            fieldsInt.zip(fieldsString).foreach { case ((name, pInt), (_, pString)) =>
              val tInt = pInt.tpe.Underlying
              val tString = pString.tpe.Underlying
              if (tInt =:= IntType && tString =:= StringType) {
                directFields += name
              } else if (tInt =:= tString) {
                // Invariant
              } else {
                nestedFields += name
              }
            }

            if (nestedFields.nonEmpty) {
              runSafe {
                failDerivation[Unit](
                  CatsDerivationError.UnsupportedFieldShape(
                    "Apply",
                    nestedFields.mkString(", "),
                    "nested type constructors are not supported - " +
                      "only direct type parameter fields (A) and invariant fields are supported"
                  )
                )
              }
            }

            val directFieldSet: Set[String] = directFields.toSet

            // Pre-load extensions before entering the quote
            runSafe {
              Environment.loadStandardExtensions().toMIO(allowFailures = false).map(_ => ())
            }

            // ap still needs the erased approach: ff: F[A => B] and fa: F[A] both need F[Any] for field extraction
            implicit val AnyType: Type[Any] = ApplyTypes.Any
            implicit val FAnyType: Type[F[Any]] = FCtor.apply[Any]

            val caseClass = runSafe(parseCaseClassMIO[F[Any]]("F[Any]"))

            val doAp: (Expr[F[Any]], Expr[F[Any]]) => Expr[F[Any]] = (ffExpr, faExpr) =>
              runSafe {
                deriveApplyApBody[F](caseClass, directFieldSet, ffExpr, faExpr)
              }

            import hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories
            Expr.quote {
              CatsDerivationFactories.applyInstance[F](
                mapFn = {
                  (fa: F[CatsDerivationFactories.W1], f: CatsDerivationFactories.W1 => CatsDerivationFactories.W2) =>
                    val _ = fa
                    val _ = f
                    Expr.splice {
                      runSafe {
                        deriveApplyMapBody[F, CatsDerivationFactories.W1, CatsDerivationFactories.W2](
                          FCtor,
                          directFieldSet,
                          Expr.quote(fa),
                          Expr.quote(f)
                        )(
                          Type.of[CatsDerivationFactories.W1],
                          Type.of[CatsDerivationFactories.W2]
                        )
                      }
                    }
                },
                apFn = {
                  (
                      ff: F[CatsDerivationFactories.W1 => CatsDerivationFactories.W2],
                      fa: F[CatsDerivationFactories.W1]
                  ) =>
                    val anyFf: F[Any] = ff.asInstanceOf[F[Any]]
                    val anyFa: F[Any] = fa.asInstanceOf[F[Any]]
                    val _ = anyFf
                    val _ = anyFa
                    Expr.splice(doAp(Expr.quote(anyFf), Expr.quote(anyFa))).asInstanceOf[F[CatsDerivationFactories.W2]]
                }
              )
            }
          }
        }
      }
      .map(withInstanceScopedVals(_))
      .flatTap(result => Log.info(s"Derived final result: ${result.prettyPrint}"))
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogApplyDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogApplyDerivation) RenderFrom(Log.Level.Info) else DontRender,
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
  private def deriveApplyMapBody[F[_], A, B](
      FCtor: Type.Ctor1[F],
      directFields: Set[String],
      faExpr: Expr[F[A]],
      fExpr: Expr[A => B]
  )(implicit AType: Type[A], BType: Type[B]): MIO[Expr[F[B]]] = {
    implicit val FAType: Type[F[A]] = FCtor.apply[A]
    implicit val FBType: Type[F[B]] = FCtor.apply[B]

    parseCaseClassMIO[F[A]]("F[A]").parTuple(parseCaseClassMIO[F[B]]("F[B]")).flatMap { case (caseClass, caseClassB) =>
      val fields = allCaseFieldValuesAt(caseClass, faExpr).toList

      val mappedFields: List[(String, Expr_??)] = fields.map { case (fieldName, fieldValue) =>
        import fieldValue.Underlying as Field
        val fieldExpr = fieldValue.value.asInstanceOf[Expr[Field]]

        if (directFields.contains(fieldName)) {
          val mapped: Expr[B] = Expr.quote(Expr.splice(fExpr)(Expr.splice(fieldExpr.asInstanceOf[Expr[A]])))
          (fieldName, mapped.as_??)
        } else {
          (fieldName, fieldExpr.as_??)
        }
      }

      constructInstanceFree(caseClassB.primaryConstructor, "Constructor", "mapped result")(mappedFields.toMap)
        .map(constructExpr => constructExpr.value.asInstanceOf[Expr[F[B]]])
    }
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def deriveApplyApBody[F[_]](
      caseClass: CaseClass[F[Any]],
      directFields: Set[String],
      ffExpr: Expr[F[Any]],
      faExpr: Expr[F[Any]]
  )(implicit FCtor: Type.Ctor1[F], FAnyType: Type[F[Any]], AnyType: Type[Any]): MIO[Expr[F[Any]]] = {
    val fieldsFF = allCaseFieldValuesAt(caseClass, ffExpr).toList
    val fieldsFA = allCaseFieldValuesAt(caseClass, faExpr).toList

    val apFieldsMIO: MIO[List[(String, Expr_??)]] =
      fieldsFF.zip(fieldsFA).traverse { case ((fieldName, ffFieldValue), (_, faFieldValue)) =>
        import ffFieldValue.Underlying as Field
        val ffField = ffFieldValue.value.asInstanceOf[Expr[Field]]
        val faField = faFieldValue.value.asInstanceOf[Expr[Field]]

        if (directFields.contains(fieldName)) {
          // Direct field: ff's value is a function (A => B at runtime), apply to fa's value
          val applied: Expr[Any] = Expr.quote(
            Expr.splice(ffField).asInstanceOf[Any => Any].apply(Expr.splice(faField).asInstanceOf[Any])
          )
          MIO.pure((fieldName, applied.as_??))
        } else {
          // Invariant field: combine using Semigroup
          ApplyTypes
            .Semigroup[Field]
            .summonExprIgnoring()
            .toEither
            .map(instanceScoped(_)(using ApplyTypes.Semigroup[Field])) match {
            case Right(sgExpr) =>
              val combined: Expr[Field] = Expr.quote(
                Expr.splice(sgExpr).combine(Expr.splice(ffField), Expr.splice(faField))
              )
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
      }

    apFieldsMIO.flatMap { apFields =>
      constructInstanceFree(caseClass.primaryConstructor, "Constructor", "ap result")(apFields.toMap)
        .map(constructExpr => constructExpr.value.asInstanceOf[Expr[F[Any]]])
    }
  }

  protected object ApplyTypes {
    val Any: Type.Lazy[Any] = Type.Lazy(Type.of[Any])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    def Semigroup: Type.Ctor1[cats.kernel.Semigroup] = Type.Ctor1.of[cats.kernel.Semigroup]
    val LogDerivation: Type[hearth.kindlings.catsderivation.LogDerivation] =
      Type.of[hearth.kindlings.catsderivation.LogDerivation]
  }

  def shouldWeLogApplyDerivation: Boolean = {
    implicit val LogDerivationType: Type[LogDerivation] = ApplyTypes.LogDerivation
    Expr.summonImplicit[LogDerivation].isDefined || (for {
      data <- Environment.typedSettings.toOption
      cd <- data.get("catsDerivation")
      shouldLog <- cd.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
  }
}
