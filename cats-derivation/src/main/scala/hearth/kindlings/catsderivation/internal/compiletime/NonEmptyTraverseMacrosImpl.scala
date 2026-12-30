package hearth.kindlings.catsderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.catsderivation.LogDerivation

/** NonEmptyTraverse derivation: nonEmptyTraverse + traverse + reduceLeftTo + reduceRightTo + foldLeft + foldRight +
  * map.
  *
  * Extends both Traverse and Reducible. The key method `nonEmptyTraverse` uses Apply[G] (not Applicative[G]) since the
  * structure is guaranteed non-empty. Uses the same LambdaBuilder-based extract/reconstruct approach as Traverse.
  *
  * For nonEmptyTraverse, instead of seeding with G.pure (which requires Applicative), we seed with the first field
  * mapped through f (giving G[B]), then combine remaining fields using G.map2.
  */
@CrossMacroBundle
trait NonEmptyTraverseMacrosImpl
    extends CatsDerivationTimeout
    with CatsDerivationErrorSupport
    with WrappedFieldsSupport {
  this: MacroCommons & StdExtensions =>

  /** `cats.NonEmptyTraverse.derived`: an extension of the companion, whose value the derivation does not need. */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveNonEmptyTraverseViaCompanion[F[_]](companion: Expr[cats.NonEmptyTraverse.type])(implicit
      FCtor: Type.Ctor1[F]
  ): Expr[cats.NonEmptyTraverse[F]] =
    deriveNonEmptyTraverse[F](FCtor)

  @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
  def deriveNonEmptyTraverse[F[_]](FCtor0: Type.Ctor1[F]): Expr[cats.NonEmptyTraverse[F]] = {
    // `Type[cats.NonEmptyTraverse[F]]` built cross-platform from `F`'s constructor (Hearth `Type.CtorK1#apply`).
    val NETFType: Type[cats.NonEmptyTraverse[F]] = Type.CtorK1.of[cats.NonEmptyTraverse].apply[F](using FCtor0)
    val macroName = "NonEmptyTraverse.derived"
    enforceDerivationPolicyOrAbort(NETFType.prettyPrint)
    enforceAccessibleCaseFieldsOfOrAbort(FCtor0)
    // Fields wrapping the type parameter (`List[A]`, `Option[F[A]]`, ...): built field by field, like kittens.
    if (hasWrappedFields[F](using FCtor0))
      return runWrappedFieldsDerivation[F, cats.NonEmptyTraverse[F]](
        WrappedTC.NonEmptyTraverse,
        "NonEmptyTraverse.derived"
      )(using NETFType, FCtor0)

    implicit val FCtor: Type.Ctor1[F] = FCtor0
    implicit val NETFT: Type[cats.NonEmptyTraverse[F]] = NETFType
    implicit val AnyType: Type[Any] = NETTypes.Any
    implicit val FAnyType: Type[F[Any]] = FCtor.apply[Any]
    implicit val EvalAnyType: Type[cats.Eval[Any]] = NETTypes.EvalAny
    implicit val ListAnyType: Type[List[Any]] = NETTypes.ListAny

    Log
      .namedScope(s"Deriving NonEmptyTraverse at: ${Environment.currentPosition.prettyPrint}") {
        orErasedInstance[F, cats.NonEmptyTraverse[F]](ErasedTC.NonEmptyTraverse) {
          CaseClass.parse[F[Any]].toEither match {
            case Right(caseClass) =>
              MIO.scope {
                implicit val IntType: Type[Int] = NETTypes.Int
                implicit val StringType: Type[String] = NETTypes.String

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
                        "NonEmptyTraverse",
                        nestedFields.mkString(", "),
                        "the fields contain nested type constructors - " +
                          "only direct type parameter fields (A) and invariant fields are supported"
                      )
                    )
                  }
                }

                if (directFields.isEmpty) {
                  runSafe {
                    failDerivation[Unit](
                      CatsDerivationError.DerivationFailed(
                        "NonEmptyTraverse",
                        "no direct type parameter fields found - " +
                          "NonEmptyTraverse requires at least one field of the type parameter"
                      )
                    )
                  }
                }

                val directFieldSet: Set[String] = directFields.toSet

                // Pre-load extensions eagerly
                val _ = runSafe {
                  Environment.loadStandardExtensions().toMIO(allowFailures = false)
                }

                // Extract direct fields: Any => List[Any]
                val extractDirect: Expr[Any => List[Any]] = runSafe {
                  deriveNETExtractDirectFields[F](caseClass, directFieldSet)
                }

                // Reconstruct: (List[Any], Any) => Any
                val reconstructFn: Expr[(List[Any], Any) => Any] = runSafe {
                  deriveNETReconstructFromList[F](caseClass, directFieldSet)
                }

                // FoldLeft body
                val doFoldLeft: (Expr[F[Any]], Expr[Any], Expr[(Any, Any) => Any]) => Expr[Any] =
                  (faExpr, bExpr, fExpr) =>
                    runSafe {
                      deriveNETFoldLeftBody[F](caseClass, directFieldSet, faExpr, bExpr, fExpr)
                    }

                // FoldRight body
                val doFoldRight
                    : (Expr[F[Any]], Expr[cats.Eval[Any]], Expr[(Any, cats.Eval[Any]) => cats.Eval[Any]]) => Expr[
                      cats.Eval[Any]
                    ] =
                  (faExpr, lbExpr, fExpr) =>
                    runSafe {
                      deriveNETFoldRightBody[F](caseClass, directFieldSet, faExpr, lbExpr, fExpr)
                    }

                // ReduceLeftTo body
                val doReduceLeftTo: (Expr[F[Any]], Expr[Any => Any], Expr[(Any, Any) => Any]) => Expr[Any] =
                  (faExpr, fExpr, gExpr) =>
                    runSafe {
                      deriveNETReduceLeftToBody[F](caseClass, directFieldSet, faExpr, fExpr, gExpr)
                    }

                // ReduceRightTo body
                val doReduceRightTo
                    : (Expr[F[Any]], Expr[Any => Any], Expr[(Any, cats.Eval[Any]) => cats.Eval[Any]]) => Expr[
                      cats.Eval[Any]
                    ] =
                  (faExpr, fExpr, gExpr) =>
                    runSafe {
                      deriveNETReduceRightToBody[F](caseClass, directFieldSet, faExpr, fExpr, gExpr)
                    }

                import hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories
                Expr.quote {
                  CatsDerivationFactories.nonEmptyTraverseInstance[F](
                    nonEmptyTraverseFn = { (fa: F[CatsDerivationFactories.W1], fAny: Any, gAny: Any) =>
                      val anyFa: F[Any] = fa.asInstanceOf[F[Any]]
                      val f = fAny.asInstanceOf[Any => CatsDerivationFactories.AnyF[Any]]
                      val G = gAny.asInstanceOf[cats.Apply[CatsDerivationFactories.AnyF]]
                      val _ = anyFa
                      val _ = f
                      val _ = G
                      val extract: Any => List[Any] = Expr.splice(extractDirect)
                      val _ = extract
                      val recon: (List[Any], Any) => Any = Expr.splice(reconstructFn)
                      val _ = recon
                      val directValues: List[Any] = extract(anyFa)
                      // Non-empty: seed with first element mapped through f, combine rest with G.map2
                      val gSeed: CatsDerivationFactories.AnyF[List[Any]] =
                        G.map[Any, List[Any]](f(directValues.head))((a: Any) => List(a))
                      val gList: CatsDerivationFactories.AnyF[List[Any]] =
                        directValues.tail.foldLeft(gSeed) { (gacc, v) =>
                          G.map2[List[Any], Any, List[Any]](gacc, f(v)) { (acc, a) =>
                            acc :+ a
                          }
                        }
                      G.map[List[Any], Any](gList)(newVals => recon(newVals, anyFa))
                    },
                    reduceLeftToFn = { (fa: F[CatsDerivationFactories.W1], fAny: Any, gAny: Any) =>
                      val anyFa: F[Any] = fa.asInstanceOf[F[Any]]
                      val anyF: Any => Any = fAny.asInstanceOf[Any => Any]
                      val anyG: (Any, Any) => Any = gAny.asInstanceOf[(Any, Any) => Any]
                      val _ = anyFa
                      val _ = anyF
                      val _ = anyG
                      Expr
                        .splice(doReduceLeftTo(Expr.quote(anyFa), Expr.quote(anyF), Expr.quote(anyG)))
                        .asInstanceOf[Any]
                    },
                    reduceRightToFn = { (fa: F[CatsDerivationFactories.W1], fAny: Any, gAny: Any) =>
                      val anyFa: F[Any] = fa.asInstanceOf[F[Any]]
                      val anyF: Any => Any = fAny.asInstanceOf[Any => Any]
                      val anyG: (Any, cats.Eval[Any]) => cats.Eval[Any] =
                        gAny.asInstanceOf[(Any, cats.Eval[Any]) => cats.Eval[Any]]
                      val _ = anyFa
                      val _ = anyF
                      val _ = anyG
                      Expr
                        .splice(doReduceRightTo(Expr.quote(anyFa), Expr.quote(anyF), Expr.quote(anyG)))
                        .asInstanceOf[Any]
                    },
                    foldLeftFn = { (fa: F[CatsDerivationFactories.W1], anyB: Any, anyF: (Any, Any) => Any) =>
                      val anyFa: F[Any] = fa.asInstanceOf[F[Any]]
                      val _ = anyFa
                      val _ = anyB
                      val _ = anyF
                      Expr
                        .splice(doFoldLeft(Expr.quote(anyFa), Expr.quote(anyB), Expr.quote(anyF)))
                        .asInstanceOf[Any]
                    },
                    foldRightFn = {
                      (
                          fa: F[CatsDerivationFactories.W1],
                          anyLb: cats.Eval[Any],
                          anyF: (Any, cats.Eval[Any]) => cats.Eval[Any]
                      ) =>
                        val anyFa: F[Any] = fa.asInstanceOf[F[Any]]
                        val _ = anyFa
                        val _ = anyLb
                        val _ = anyF
                        Expr
                          .splice(doFoldRight(Expr.quote(anyFa), Expr.quote(anyLb), Expr.quote(anyF)))
                          .asInstanceOf[cats.Eval[Any]]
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
        infoRendering = if (shouldWeLogNETDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogNETDerivation) RenderFrom(Log.Level.Info) else DontRender,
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
  private def deriveNETExtractDirectFields[F[_]](
      caseClass: CaseClass[F[Any]],
      directFields: Set[String]
  )(implicit
      FCtor: Type.Ctor1[F],
      FAnyType: Type[F[Any]],
      AnyType: Type[Any],
      ListAnyType: Type[List[Any]]
  ): MIO[Expr[Any => List[Any]]] = {
    val lambda = LambdaBuilder.of1[Any]("fa").buildWith { faExpr0 =>
      val faExpr: Expr[F[Any]] = Expr.quote(Expr.splice(faExpr0).asInstanceOf[F[Any]])
      val fields = allCaseFieldValuesAt(caseClass, faExpr).toList
      val directExprs: List[Expr[Any]] = fields.collect {
        case (fieldName, fieldValue) if directFields.contains(fieldName) =>
          import fieldValue.Underlying as Field
          fieldValue.value.asInstanceOf[Expr[Field]].upcast[Any]
      }
      listOf[Any](directExprs)(using Type.of[Any])
    }
    MIO.pure(lambda)
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def deriveNETReconstructFromList[F[_]](
      caseClass: CaseClass[F[Any]],
      directFields: Set[String]
  )(implicit
      FCtor: Type.Ctor1[F],
      FAnyType: Type[F[Any]],
      AnyType: Type[Any],
      ListAnyType: Type[List[Any]]
  ): MIO[Expr[(List[Any], Any) => Any]] =
    // LambdaBuilder callbacks are synchronous and cannot return MIO, so failures inside the
    // callback throw the typed CatsDerivationError; the enclosing MIO(...) converts the
    // NonFatal throw into a proper MIO error-channel failure.
    MIO {
      LambdaBuilder.of2[List[Any], Any]("newVals", "original").buildWith { case (newValsExpr, originalExpr) =>
        val faExpr: Expr[F[Any]] = Expr.quote(Expr.splice(originalExpr).asInstanceOf[F[Any]])
        val fields = allCaseFieldValuesAt(caseClass, faExpr).toList
        var currentList: Expr[List[Any]] = newValsExpr
        val fieldExprs: List[(String, Expr_??)] = fields.map { case (fieldName, fieldValue) =>
          import fieldValue.Underlying as Field
          if (directFields.contains(fieldName)) {
            val headExpr: Expr[Any] = Expr.quote(Expr.splice(currentList).head)
            val tailExpr: Expr[List[Any]] = Expr.quote(Expr.splice(currentList).tail)
            currentList = tailExpr
            (fieldName, headExpr.as_??)
          } else {
            (fieldName, fieldValue.value.asInstanceOf[Expr[Field]].as_??)
          }
        }
        foldInstanceFree(caseClass.primaryConstructor, "Constructor")(
          onTypes = _ => Map.empty,
          onValues = _ => fieldExprs.toMap
        ) match {
          case Right(constructExpr) => constructExpr.value.asInstanceOf[Expr[Any]]
          case Left(error)          =>
            throw CatsDerivationError.CannotConstructResult("traversed result", error)
        }
      }
    }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def deriveNETFoldLeftBody[F[_]](
      caseClass: CaseClass[F[Any]],
      directFields: Set[String],
      faExpr: Expr[F[Any]],
      bExpr: Expr[Any],
      fExpr: Expr[(Any, Any) => Any]
  )(implicit FCtor: Type.Ctor1[F], FAnyType: Type[F[Any]], AnyType: Type[Any]): MIO[Expr[Any]] = {
    val fields = allCaseFieldValuesAt(caseClass, faExpr).toList
    val directFieldExprs: List[Expr[Any]] = fields.collect {
      case (fieldName, fieldValue) if directFields.contains(fieldName) =>
        import fieldValue.Underlying as Field
        fieldValue.value.asInstanceOf[Expr[Field]].upcast[Any]
    }
    val result = directFieldExprs.foldLeft(bExpr) { (acc, fieldExpr) =>
      Expr.quote(Expr.splice(fExpr)(Expr.splice(acc), Expr.splice(fieldExpr)))
    }
    MIO.pure(result)
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def deriveNETFoldRightBody[F[_]](
      caseClass: CaseClass[F[Any]],
      directFields: Set[String],
      faExpr: Expr[F[Any]],
      lbExpr: Expr[cats.Eval[Any]],
      fExpr: Expr[(Any, cats.Eval[Any]) => cats.Eval[Any]]
  )(implicit
      FCtor: Type.Ctor1[F],
      FAnyType: Type[F[Any]],
      AnyType: Type[Any],
      EvalAnyType: Type[cats.Eval[Any]]
  ): MIO[Expr[cats.Eval[Any]]] = {
    val fields = allCaseFieldValuesAt(caseClass, faExpr).toList
    val directFieldExprs: List[Expr[Any]] = fields.collect {
      case (fieldName, fieldValue) if directFields.contains(fieldName) =>
        import fieldValue.Underlying as Field
        fieldValue.value.asInstanceOf[Expr[Field]].upcast[Any]
    }
    val result = directFieldExprs.foldRight(lbExpr) { (fieldExpr, acc) =>
      Expr.quote(Expr.splice(fExpr)(Expr.splice(fieldExpr), _root_.cats.Eval.defer(Expr.splice(acc))))
    }
    MIO.pure(result)
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def deriveNETReduceLeftToBody[F[_]](
      caseClass: CaseClass[F[Any]],
      directFields: Set[String],
      faExpr: Expr[F[Any]],
      fExpr: Expr[Any => Any],
      gExpr: Expr[(Any, Any) => Any]
  )(implicit FCtor: Type.Ctor1[F], FAnyType: Type[F[Any]], AnyType: Type[Any]): MIO[Expr[Any]] = {
    val fields = allCaseFieldValuesAt(caseClass, faExpr).toList
    val directFieldExprs: List[Expr[Any]] = fields.collect {
      case (fieldName, fieldValue) if directFields.contains(fieldName) =>
        import fieldValue.Underlying as Field
        fieldValue.value.asInstanceOf[Expr[Field]].upcast[Any]
    }
    val head = directFieldExprs.head
    val tail = directFieldExprs.tail
    val seed: Expr[Any] = Expr.quote(Expr.splice(fExpr)(Expr.splice(head)))
    val result = tail.foldLeft(seed) { (acc, fieldExpr) =>
      Expr.quote(Expr.splice(gExpr)(Expr.splice(acc), Expr.splice(fieldExpr)))
    }
    MIO.pure(result)
  }

  @scala.annotation.nowarn("msg=is never used|unused implicit parameter")
  private def deriveNETReduceRightToBody[F[_]](
      caseClass: CaseClass[F[Any]],
      directFields: Set[String],
      faExpr: Expr[F[Any]],
      fExpr: Expr[Any => Any],
      gExpr: Expr[(Any, cats.Eval[Any]) => cats.Eval[Any]]
  )(implicit
      FCtor: Type.Ctor1[F],
      FAnyType: Type[F[Any]],
      AnyType: Type[Any],
      EvalAnyType: Type[cats.Eval[Any]]
  ): MIO[Expr[cats.Eval[Any]]] = {
    val fields = allCaseFieldValuesAt(caseClass, faExpr).toList
    val directFieldExprs: List[Expr[Any]] = fields.collect {
      case (fieldName, fieldValue) if directFields.contains(fieldName) =>
        import fieldValue.Underlying as Field
        fieldValue.value.asInstanceOf[Expr[Field]].upcast[Any]
    }
    val last = directFieldExprs.last
    val init = directFieldExprs.init
    val seed: Expr[cats.Eval[Any]] = Expr.quote(cats.Eval.later(Expr.splice(fExpr)(Expr.splice(last)): Any))
    val result = init.foldRight(seed) { (fieldExpr, acc) =>
      Expr.quote(Expr.splice(gExpr)(Expr.splice(fieldExpr), _root_.cats.Eval.defer(Expr.splice(acc))))
    }
    MIO.pure(result)
  }

  protected object NETTypes {
    val Any: Type.Lazy[Any] = Type.Lazy(Type.of[Any])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    def EvalAny: Type[cats.Eval[Any]] = Type.of[cats.Eval[Any]]
    def ListAny: Type[List[Any]] = Type.of[List[Any]]
    val LogDerivation: Type[hearth.kindlings.catsderivation.LogDerivation] =
      Type.of[hearth.kindlings.catsderivation.LogDerivation]
  }

  def shouldWeLogNETDerivation: Boolean = {
    implicit val LogDerivationType: Type[LogDerivation] = NETTypes.LogDerivation
    Expr.summonImplicit[LogDerivation].isDefined || (for {
      data <- Environment.typedSettings.toOption
      cd <- data.get("catsDerivation")
      shouldLog <- cd.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
  }
}
