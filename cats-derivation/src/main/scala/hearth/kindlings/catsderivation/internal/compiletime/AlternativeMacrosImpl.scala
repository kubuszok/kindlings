package hearth.kindlings.catsderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.fp.instances.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.catsderivation.LogDerivation

/** Alternative derivation: NonEmptyAlternative (pure + ap + map + combineK) + MonoidK (empty).
  *
  * Uses free type variables for pure and map methods, relying on Hearth 0.2.0-264+ cross-quotes support for
  * method-level type parameters inside Expr.quote/Expr.splice.
  *
  * Keeps erased approach (F[Any]) for:
  *   - empty[A]: summons Monoid for field types at macro time, doesn't use A
  *   - ap[A, B]: needs F[Any] erasure because ff: F[A => B] and fa: F[A] have different type parameters
  *   - combineK[A]: summons Semigroup for field types at macro time, needs concrete types
  */
@CrossMacroBundle
trait AlternativeMacrosImpl extends CatsDerivationTimeout with CatsDerivationErrorSupport with WrappedFieldsSupport {
  this: MacroCommons & StdExtensions =>

  /** `cats.Alternative.derived`: an extension of the companion, whose value the derivation does not need. */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveAlternativeViaCompanion[F[_]](companion: Expr[cats.Alternative.type])(implicit
      FCtor: Type.Ctor1[F]
  ): Expr[cats.Alternative[F]] =
    deriveAlternative[F](FCtor)

  @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
  def deriveAlternative[F[_]](FCtor0: Type.Ctor1[F]): Expr[cats.Alternative[F]] = {
    // `Type[cats.Alternative[F]]` built cross-platform from `F`'s constructor (Hearth `Type.CtorK1#apply`).
    val AltFType: Type[cats.Alternative[F]] = Type.CtorK1.of[cats.Alternative].apply[F](using FCtor0)
    val macroName = "Alternative.derived"
    enforceDerivationPolicyOrAbort(AltFType.prettyPrint)
    enforceAccessibleCaseFieldsOfOrAbort(FCtor0)
    // Fields wrapping the type parameter (`List[A]`, `Option[F[A]]`, ...): built field by field, like kittens.
    if (hasWrappedFields[F](using FCtor0))
      return runWrappedFieldsDerivation[F, cats.Alternative[F]](WrappedTC.Alternative, "Alternative.derived")(using
        AltFType,
        FCtor0
      )

    implicit val FCtor: Type.Ctor1[F] = FCtor0
    implicit val AltFT: Type[cats.Alternative[F]] = AltFType

    Log
      .namedScope(s"Deriving Alternative at: ${Environment.currentPosition.prettyPrint}") {
        orErasedInstance[F, cats.Alternative[F]](ErasedTC.Alternative) {
          MIO.scope {
            implicit val IntType: Type[Int] = AltTypes.Int
            implicit val StringType: Type[String] = AltTypes.String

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
                    "Alternative",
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

            // Erased types needed by empty, ap, and combineK
            implicit val AnyType: Type[Any] = AltTypes.Any
            implicit val FAnyType: Type[F[Any]] = FCtor.apply[Any]

            val caseClassAny = runSafe(parseCaseClassMIO[F[Any]]("F[Any]"))

            val doEmpty: Expr[F[Any]] = runSafe {
              deriveAltEmptyBody[F](caseClassAny)
            }

            val doAp: (Expr[F[Any]], Expr[F[Any]]) => Expr[F[Any]] = (ffExpr, faExpr) =>
              runSafe {
                deriveAltApBody[F](caseClassAny, directFieldSet, ffExpr, faExpr)
              }

            val doCombineK: (Expr[F[Any]], Expr[F[Any]]) => Expr[F[Any]] = (xExpr, yExpr) =>
              runSafe {
                deriveAltCombineKBody[F](caseClassAny, xExpr, yExpr)
              }

            val doPure: Expr[Any] => Expr[F[Any]] =
              (aExpr: Expr[Any]) => runSafe(deriveAltPureBody[F, Any](FCtor, directFieldSet, aExpr)(AnyType))

            import hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories
            Expr.quote {
              CatsDerivationFactories.alternativeInstance[F](
                pureFn = { (aAny: Any) =>
                  val _ = aAny
                  Expr.splice(doPure(Expr.quote(aAny))).asInstanceOf[F[CatsDerivationFactories.W1]]
                },
                mapFn = {
                  (fa: F[CatsDerivationFactories.W1], f: CatsDerivationFactories.W1 => CatsDerivationFactories.W2) =>
                    val _ = fa
                    val _ = f
                    Expr.splice {
                      runSafe {
                        deriveAltMapBody[F, CatsDerivationFactories.W1, CatsDerivationFactories.W2](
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
                },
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
        }
      }
      .map(withInstanceScopedVals(_))
      .flatTap(result => Log.info(s"Derived final result: ${result.prettyPrint}"))
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogAltDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogAltDerivation) RenderFrom(Log.Level.Info) else DontRender,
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
  private def deriveAltEmptyBody[F[_]](
      caseClass: CaseClass[F[Any]]
  )(implicit FCtor: Type.Ctor1[F], FAnyType: Type[F[Any]], AnyType: Type[Any]): MIO[Expr[F[Any]]] = {
    val fields = caseClass.primaryConstructor.totalParameters.flatten.toList

    val fieldExprsMIO: MIO[List[(String, Expr_??)]] = fields.traverse { case (fieldName, param) =>
      import param.tpe.Underlying as Field

      AltTypes.Monoid[Field].summonExprIgnoring().toEither.map(instanceScoped(_)(using AltTypes.Monoid[Field])) match {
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

  @scala.annotation.nowarn("msg=is never used|unused explicit parameter|unused implicit parameter")
  private def deriveAltPureBody[F[_], A](
      FCtor: Type.Ctor1[F],
      directFields: Set[String],
      aExpr: Expr[A]
  )(implicit AType: Type[A]): MIO[Expr[F[A]]] = {
    implicit val FAType: Type[F[A]] = FCtor.apply[A]

    parseCaseClassMIO[F[A]]("F[A]").flatMap { caseClass =>
      val fields = caseClass.primaryConstructor.totalParameters.flatten.toList

      val fieldExprsMIO: MIO[List[(String, Expr_??)]] = fields.traverse { case (fieldName, param) =>
        import param.tpe.Underlying as Field

        if (directFields.contains(fieldName)) {
          MIO.pure((fieldName, aExpr.as_??))
        } else {
          AltTypes
            .Monoid[Field]
            .summonExprIgnoring()
            .toEither
            .map(instanceScoped(_)(using AltTypes.Monoid[Field])) match {
            case Right(monoidExpr) =>
              val emptyValue: Expr[Field] = Expr.quote(Expr.splice(monoidExpr).empty)
              MIO.pure((fieldName, emptyValue.as_??))
            case Left(reason) =>
              failDerivation(
                CatsDerivationError.MissingInstanceForField(
                  "Monoid",
                  fieldName,
                  Type[F[A]].prettyPrint,
                  Some(s"${Field.prettyPrint}: $reason")
                )
              )
          }
        }
      }

      fieldExprsMIO.flatMap { fieldExprs =>
        constructInstanceFree(caseClass.primaryConstructor, "Constructor", "pure result")(fieldExprs.toMap)
          .map(constructExpr => constructExpr.value.asInstanceOf[Expr[F[A]]])
      }
    }
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def deriveAltMapBody[F[_], A, B](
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
  private def deriveAltApBody[F[_]](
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
          val applied: Expr[Any] = Expr.quote(
            Expr.splice(ffField).asInstanceOf[Any => Any].apply(Expr.splice(faField).asInstanceOf[Any])
          )
          MIO.pure((fieldName, applied.as_??))
        } else {
          AltTypes
            .Semigroup[Field]
            .summonExprIgnoring()
            .toEither
            .map(instanceScoped(_)(using AltTypes.Semigroup[Field])) match {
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

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def deriveAltCombineKBody[F[_]](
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

        AltTypes
          .Semigroup[Field]
          .summonExprIgnoring()
          .toEither
          .map(instanceScoped(_)(using AltTypes.Semigroup[Field])) match {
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

  protected object AltTypes {
    val Any: Type.Lazy[Any] = Type.Lazy(Type.of[Any])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    def Semigroup: Type.Ctor1[cats.kernel.Semigroup] = Type.Ctor1.of[cats.kernel.Semigroup]
    def Monoid: Type.Ctor1[cats.kernel.Monoid] = Type.Ctor1.of[cats.kernel.Monoid]
    val LogDerivation: Type[hearth.kindlings.catsderivation.LogDerivation] =
      Type.of[hearth.kindlings.catsderivation.LogDerivation]
  }

  def shouldWeLogAltDerivation: Boolean = {
    implicit val LogDerivationType: Type[LogDerivation] = AltTypes.LogDerivation
    Expr.summonImplicit[LogDerivation].isDefined || (for {
      data <- Environment.typedSettings.toOption
      cd <- data.get("catsDerivation")
      shouldLog <- cd.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
  }
}
