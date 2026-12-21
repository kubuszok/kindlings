package hearth.kindlings.pureconfigderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.data.NonEmptyList
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.pureconfigderivation.KindlingsProductHint
import hearth.kindlings.pureconfigderivation.annotations.{configKey, transientField}
import hearth.kindlings.pureconfigderivation.internal.runtime.PureConfigDerivationUtils
import pureconfig.{ConfigCursor, ConfigObjectCursor, ConfigReader}
import pureconfig.error.ConfigReaderFailures

trait ReaderHandleAsCaseClassRuleImpl {
  this: ReaderMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object ReaderHandleAsCaseClassRule extends ReaderDerivationRule("handle as case class when possible") {

    def apply[A: ReaderCtx]: MIO[Rule.Applicability[Expr[Either[ConfigReaderFailures, A]]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as a case class") >> {
        CaseClass.parse[A].toEither match {
          case Right(caseClass) =>
            decodeCaseClassFields[A](caseClass).map(Rule.matched)

          case Left(reason) =>
            MIO.pure(Rule.yielded(reason))
        }
      }

    @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
    private[rules] def decodeCaseClassFields[A: ReaderCtx](
        caseClass: CaseClass[A]
    ): MIO[Expr[Either[ConfigReaderFailures, A]]] = {
      implicit val StringT: Type[String] = RTypes.String
      implicit val SetStringT: Type[Set[String]] = RTypes.SetString
      implicit val ConfigCursorT: Type[ConfigCursor] = RTypes.ConfigCursor
      implicit val ConfigObjectCursorT: Type[ConfigObjectCursor] = RTypes.ConfigObjectCursor
      implicit val FailuresT: Type[ConfigReaderFailures] = RTypes.ConfigReaderFailures
      implicit val BooleanT: Type[Boolean] = RTypes.Boolean
      implicit val FuncT: Type[String => String] = RTypes.StringToString
      implicit val configKeyT: Type[configKey] = RTypes.ConfigKey
      implicit val transientFieldT: Type[transientField] = RTypes.TransientField
      implicit val ProductHintT: Type[KindlingsProductHint[A]] = RTypes.kindlingsProductHintType[A]

      // Per-type override: if the user has provided an implicit `KindlingsProductHint[A]`
      // for this specific case class, use it for `transformMemberNames` / `useDefaults`
      // (and `allowUnknownKeys` once strict mode is wired). Otherwise fall back to the
      // global `PureConfig` config in scope at the entry point.
      val maybeHint: Option[Expr[KindlingsProductHint[A]]] = Expr.summonImplicit[KindlingsProductHint[A]].toOption

      // When no per-type hint is present and the global config was evaluable at compile time,
      // we can pre-compute transformMemberNames(fieldName) as constant strings — eliminating
      // the expensive runtime regex in CapitalizedWordsNamingConvention.toTokens on every decode.
      val preComputedTransform: Option[String => String] = maybeHint match {
        case Some(_) => None // per-type hint: can't evaluate at compile time
        case None    => rctx.evaluatedConfig.map(_.transformMemberNames)
      }

      val transformExpr: Expr[String => String] = maybeHint match {
        case Some(h) => Expr.quote(Expr.splice(h).transformMemberNames)
        case None    => Expr.quote(Expr.splice(rctx.config).transformMemberNames)
      }

      // Static knowledge of useDefaults: when evaluable + no hint, we know at compile time
      // whether default-value branches are needed.
      val staticUseDefaults: Option[Boolean] = maybeHint match {
        case Some(_) => None
        case None    => rctx.evaluatedConfig.map(_.useDefaults)
      }
      val useDefaultsExpr: Expr[Boolean] = maybeHint match {
        case Some(h) => Expr.quote(Expr.splice(h).useDefaults)
        case None    => Expr.quote(Expr.splice(rctx.config).useDefaults)
      }

      val staticAllowUnknownKeys: Option[Boolean] = maybeHint match {
        case Some(_) => None
        case None    => rctx.evaluatedConfig.map(_.allowUnknownKeys)
      }
      val allowUnknownKeysExpr: Expr[Boolean] = maybeHint match {
        case Some(h) => Expr.quote(Expr.splice(h).allowUnknownKeys)
        case None    => Expr.quote(Expr.splice(rctx.config).allowUnknownKeys)
      }

      inaccessibleConstructorReason(
        caseClass.primaryConstructor,
        "ConfigReader",
        "e.g. ConfigReader[String].emap(...)"
      ) match {
        case Some(reason) =>
          val err = ReaderDerivationError.CannotConstructType(Type[A].prettyPrint, isSingleton = false, Some(reason))
          return Log.error(err.message) >> MIO.fail(err)
        case None => // OK
      }

      val constructor = caseClass.primaryConstructor
      val fieldsList = constructor.totalParameters.flatten.toList

      fieldsList.collectFirst {
        case (name, param) if hasAnnotationType[transientField](param) && !param.hasDefault => name
      } match {
        case Some(name) =>
          val err = ReaderDerivationError.TransientFieldMissingDefault(name, Type[A].prettyPrint)
          return Log.error(err.message) >> MIO.fail(err)
        case None => // OK
      }

      val transientFields = fieldsList.filter { case (_, param) => hasAnnotationType[transientField](param) }
      val nonTransientFields = fieldsList.filter { case (_, param) => !hasAnnotationType[transientField](param) }

      val transientDefaults: Map[String, Expr_??] = transientFields.flatMap { case (fName, param) =>
        param.defaultValue.flatMap { method =>
          foldInstanceFree(method, "Default value")(
            onTypes = _ => Map.empty,
            onValues = _ => Map.empty
          ).toOption
            .map(ee => (fName, ee))
        }
      }.toMap

      NonEmptyList.fromList(nonTransientFields) match {
        case None =>
          // Zero non-transient fields: just construct from transient defaults (if any).
          caseClass
            .construct[MIO](
              new CaseClass.ConstructField[MIO] {
                def apply(field: Parameter): MIO[Expr[field.tpe.Underlying]] =
                  transientDefaults.get(field.name) match {
                    case Some(defaultExpr) =>
                      MIO.pure(defaultExpr.value.asInstanceOf[Expr[field.tpe.Underlying]])
                    case None =>
                      val err = ReaderDerivationError.CannotConstructType(
                        Type[A].prettyPrint,
                        isSingleton = false,
                        Some(s"Unexpected parameter in zero-argument case class")
                      )
                      Log.error(err.message) >> MIO.fail(err)
                  }
              },
              AtCallSite
            )
            .flatMap {
              case Some(expr) =>
                // Like upstream, the value must be an object and a strict `ProductHint` rejects every key of it.
                MIO.pure(
                  if (staticAllowUnknownKeys.contains(true))
                    Expr.quote {
                      Expr.splice(rctx.cursor).asObjectCursor.map(_ => Expr.splice(expr))
                    }
                  else
                    Expr.quote {
                      PureConfigDerivationUtils
                        .readEmptyProduct[Unit](Expr.splice(rctx.cursor), (), Expr.splice(allowUnknownKeysExpr))
                        .map(_ => Expr.splice(expr))
                    }
                )
              case None =>
                val err = ReaderDerivationError.CannotConstructType(Type[A].prettyPrint, isSingleton = false)
                Log.error(err.message) >> MIO.fail(err)
            }

        case Some(fields) =>
          implicit val AnyT: Type[Any] = RTypes.Any
          implicit val EitherFailuresAnyT: Type[Either[ConfigReaderFailures, Any]] = RTypes.EitherFailuresAny
          implicit val ArrayAnyT: Type[Array[Any]] = RTypes.ArrayAny
          implicit val ListEitherT: Type[List[Either[ConfigReaderFailures, Any]]] = RTypes.ListEitherFailuresAny
          implicit val OptionFailuresT: Type[Option[ConfigReaderFailures]] = RTypes.OptionFailures
          implicit val EitherFailuresA: Type[Either[ConfigReaderFailures, A]] = RTypes.ReaderResult[A]

          val indexedFields = fields.toList.zipWithIndex
          NonEmptyList
            .fromList(indexedFields)
            .get
            .parTraverse { case ((fName, param), reindex) =>
              import param.tpe.Underlying as Field
              val nameOverride = getAnnotationStringArg[configKey](param, "name")
              val defaultAsAnyOpt: Option[Expr[Any]] =
                if (param.hasDefault)
                  param.defaultValue.flatMap { method =>
                    foldInstanceFree(method, "Default value")(
                      onTypes = _ => Map.empty,
                      onValues = _ => Map.empty
                    ).toOption
                      .map { ee => import ee.Underlying; ee.value.upcast[Any] }
                  }
                else None
              Log.namedScope(s"Deriving reader for field $fName: ${Type[Field].prettyPrint}") {
                deriveFieldReader[Field].map { readerExpr =>
                  // Resolve the HOCON key for this field. `@configKey("custom")` always wins;
                  // otherwise apply the resolved transform (from per-type ProductHint or the
                  // global PureConfig). When the config was evaluable at compile time, we
                  // pre-compute the mapped name as a constant string — eliminating the
                  // expensive runtime regex in CapitalizedWordsNamingConvention.toTokens.
                  val constantKey: Option[String] = nameOverride.orElse(preComputedTransform.map(_(fName)))
                  val keyExpr: Expr[String] = constantKey match {
                    case Some(key) => Expr(key)
                    case None      => Expr.quote(Expr.splice(transformExpr)(Expr.splice(Expr(fName))))
                  }
                  // We splice `readerExpr` directly and call `.from(...)` on it inside the
                  // quote rather than passing it through a runtime helper with an explicit
                  // type parameter. This keeps the path-dependent `Field` type out of the
                  // quote (Scala 2's macro backend chokes on it via `asInstanceOf[Reader[Any]]`)
                  // and only casts the *result* of the reader call to `Either[…, Any]`.
                  // When we statically know useDefaults is false, defaults are never used even
                  // if the field has one — skip the useDefaults branch entirely. When statically
                  // true, unconditionally use the default on missing key (no runtime boolean check).
                  val effectiveDefault: Option[Expr[Any]] = defaultAsAnyOpt.flatMap { d =>
                    staticUseDefaults match {
                      case Some(false) => None // statically disabled: drop the default branch
                      case _           => Some(d) // statically true or unknown: keep it
                    }
                  }
                  val useDefaultsIsStaticallyTrue = staticUseDefaults.contains(true)

                  // Reads the field from the object cursor, which the reader obtains once for all the fields (a
                  // per-field `cursor.asObjectCursor.flatMap(...)` allocated a cursor, a `Right` and a lambda for
                  // every field of every read). Like upstream: the default is used for a missing key (when defaults
                  // are used), otherwise a missing key is read by readers that read missing keys (`ReadsMissingKeys`:
                  // upstream's `Option` reader, user-provided ones) and is a `KeyNotFound` for every other reader -
                  // also for a user-provided reader of an `Option` type that is not a `ReadsMissingKeys`.
                  val decodeFrom: Expr[ConfigObjectCursor] => Expr[Either[ConfigReaderFailures, Any]] =
                    effectiveDefault match {
                      case Some(defaultAnyExpr) if useDefaultsIsStaticallyTrue =>
                        // useDefaults is statically true: no runtime boolean check needed
                        objExpr =>
                          Expr.quote {
                            val obj = Expr.splice(objExpr)
                            val key = Expr.splice(keyExpr)
                            val keyCur = obj.atKeyOrUndefined(key)
                            (if (keyCur.isUndefined)
                               Right(Expr.splice(defaultAnyExpr)): Either[ConfigReaderFailures, Any]
                             else
                               PureConfigDerivationUtils.readFieldAt(obj, key, keyCur, Expr.splice(readerExpr)))
                              .asInstanceOf[Either[ConfigReaderFailures, Any]]
                          }
                      case Some(defaultAnyExpr) =>
                        // useDefaults is unknown at compile time: keep runtime check
                        objExpr =>
                          Expr.quote {
                            val obj = Expr.splice(objExpr)
                            val key = Expr.splice(keyExpr)
                            val keyCur = obj.atKeyOrUndefined(key)
                            (if (Expr.splice(useDefaultsExpr) && keyCur.isUndefined)
                               Right(Expr.splice(defaultAnyExpr)): Either[ConfigReaderFailures, Any]
                             else
                               PureConfigDerivationUtils.readFieldAt(obj, key, keyCur, Expr.splice(readerExpr)))
                              .asInstanceOf[Either[ConfigReaderFailures, Any]]
                          }
                      case None =>
                        objExpr =>
                          Expr.quote {
                            PureConfigDerivationUtils
                              .readField(Expr.splice(objExpr), Expr.splice(keyExpr), Expr.splice(readerExpr))
                              .asInstanceOf[Either[ConfigReaderFailures, Any]]
                          }
                    }
                  // The constructor argument: the field's value (read from its `Right`) cast to the field's type.
                  val makeFieldArg: Expr[Any] => (String, Expr_??) = { valExpr =>
                    (fName, castTo[Field](valExpr).as_??)
                  }
                  (decodeFrom, makeFieldArg, keyExpr, constantKey)
                }
              }
            }
            .flatMap { fieldData =>
              val decodeFroms = fieldData.toList.map(_._1)
              val makeFieldArgs = fieldData.toList.map(_._2)
              val keyExprs = fieldData.toList.map(_._3)
              val constantKeys = fieldData.toList.map(_._4)

              // The keys of every field: what upstream's `ProductHint.bottom` treats as used when it reports unknown
              // keys (`allowUnknownKeys = false`). Not needed when unknown keys are statically allowed. When every key
              // is known at compile time the set is a lazy val of the instance, built once instead of on every read.
              def keySet(keys: List[Expr[String]]): Expr[Set[String]] = {
                val keysList = listOf[String](keys)(using Type.of[String])
                Expr.quote(Expr.splice(keysList).toSet[String])
              }
              val expectedKeysMIO: MIO[Expr[Set[String]]] =
                if (staticAllowUnknownKeys.contains(true)) MIO.pure(Expr.quote(Set.empty[String]))
                else if (constantKeys.forall(_.isDefined)) {
                  val cacheKey = s"cached-expected-keys:${Type[A].plainPrint}"
                  rctx.cache.buildCachedWith(
                    cacheKey,
                    ValDefBuilder.ofLazy[Set[String]](s"expectedKeys_${Type[A].shortName}")
                  )(_ => keySet(keyExprs)) >>
                    rctx.cache.get0Ary[Set[String]](cacheKey).map(_.get)
                } else MIO.pure(keySet(keyExprs))
              expectedKeysMIO.flatMap { expectedKeysExpr =>
                def constructFF(boundValues: List[Expr[Any]]): Expr[A] = {
                  val nonTransientFieldMap: Map[String, Expr_??] =
                    makeFieldArgs.zip(boundValues).map { case (mk, v) => mk(v) }.toMap
                  val fieldMap: Map[String, Expr_??] = nonTransientFieldMap ++ transientDefaults
                  foldInstanceFree(caseClass.primaryConstructor, "Constructor")(
                    onTypes = _ => Map.empty,
                    onValues = _ => fieldMap
                  ) match {
                    case Right(constructExpr) => constructExpr.value.asInstanceOf[Expr[A]]
                    case Left(error)          =>
                      Environment.reportErrorAndAbort(
                        ReaderDerivationError
                          .CannotConstructType(Type[A].prettyPrint, isSingleton = false, Some(error))
                          .message
                      )
                  }
                }

                // Like upstream pureconfig (`ConfigReader.Result.zipWith` over the fields, then `ProductHint.bottom`),
                // every field is read and all failures are reported, followed by the unknown keys of a strict case
                // class. Each field is read by its own local def (inlined into one method, ~40 fields already exceed
                // the size HotSpot JIT-compiles) and its failures are merged as it is read; the value is constructed
                // when there are none (see FlatFieldsConstruct).
                def readAll(objectCursor: Expr[ConfigObjectCursor]): Expr[Either[ConfigReaderFailures, A]] =
                  constructAccumulating[Either[ConfigReaderFailures, Any], ConfigReaderFailures, A, Either[
                    ConfigReaderFailures,
                    A
                  ]](decodeFroms.map(_(objectCursor)))(
                    mergeErrors = (failures, r) =>
                      Expr.quote(PureConfigDerivationUtils.mergeFieldFailures(Expr.splice(failures), Expr.splice(r))),
                    valueOf = r => Expr.quote(Expr.splice(r).asInstanceOf[Right[ConfigReaderFailures, Any]].value),
                    construct = constructFF,
                    onSuccess = a => Expr.quote(Right(Expr.splice(a)): Either[ConfigReaderFailures, A]),
                    onFailure = failures => Expr.quote(Left(Expr.splice(failures)): Either[ConfigReaderFailures, A]),
                    extraErrors =
                      if (staticAllowUnknownKeys.contains(true)) None
                      else
                        Some { failures =>
                          Expr.quote {
                            if (Expr.splice(allowUnknownKeysExpr)) Expr.splice(failures)
                            else
                              PureConfigDerivationUtils.mergeUnknownKeysFailures(
                                Expr.splice(failures),
                                Expr.splice(rctx.cursor),
                                Expr.splice(expectedKeysExpr)
                              )
                          }
                        }
                  )

                MIO.pure(Expr.quote {
                  // A value that is not an object fails once (as upstream), not once per field; every field is read from
                  // the same object cursor.
                  Expr.splice(rctx.cursor).asObjectCursor match {
                    case Left(failures) => Left(failures): Either[ConfigReaderFailures, A]
                    // (a distinct name: the field reads bind their own `obj`, and Scala 2 quotes are not hygienic)
                    case Right(objectCursor) =>
                      Expr.splice(readAll(Expr.quote(objectCursor)))
                  }
                })
              }
            }
      }
    }

    /** Whether unknown keys are allowed when reading `T`: what its `KindlingsProductHint` says when there is one, the
      * global config otherwise. The first element is the answer when it is known at compile time.
      */
    @scala.annotation.nowarn("msg=is never used")
    private[rules] def allowUnknownKeysOf[T: Type](implicit ctx: ReaderCtx[?]): (Option[Boolean], Expr[Boolean]) = {
      implicit val BooleanT: Type[Boolean] = RTypes.Boolean
      implicit val ProductHintT: Type[KindlingsProductHint[T]] = RTypes.kindlingsProductHintType[T]
      Expr.summonImplicit[KindlingsProductHint[T]].toOption match {
        case Some(hint) => (None, Expr.quote(Expr.splice(hint).allowUnknownKeys))
        case None       =>
          (ctx.evaluatedConfig.map(_.allowUnknownKeys), Expr.quote(Expr.splice(ctx.config).allowUnknownKeys))
      }
    }

    /** `value.asInstanceOf[F]` (a method of its own so that `F` is a type parameter in the quote). */
    private[rules] def castTo[F: Type](value: Expr[Any]): Expr[F] = Expr.quote(Expr.splice(value).asInstanceOf[F])

    /** Derive a `ConfigReader[Field]` for a case-class field, either by summoning an implicit (filtered against our
      * auto-derivation entry points) or by recursively driving the rule chain on the field type.
      */
    @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
    private[rules] def deriveFieldReader[Field: Type](implicit ctx: ReaderCtx[?]): MIO[Expr[ConfigReader[Field]]] = {
      implicit val ConfigCursorT: Type[ConfigCursor] = RTypes.ConfigCursor
      implicit val ReaderResultField: Type[Either[ConfigReaderFailures, Field]] = RTypes.ReaderResult[Field]
      implicit val ReaderField: Type[ConfigReader[Field]] = RTypes.ConfigReader[Field]

      RTypes
        .ConfigReader[Field]
        .summonExprIgnoring(ReaderUseImplicitWhenAvailableRule.ignoredImplicits*)
        .toEither match {
        case Right(readerExpr) =>
          Log.info(s"Found implicit ConfigReader[${Type[Field].prettyPrint}]") >> ctx.cachedInstance[Field](readerExpr)
        case Left(_) =>
          Log.info(s"Building ConfigReader[${Type[Field].prettyPrint}] via recursive derivation") >>
            LambdaBuilder
              .of1[ConfigCursor]("fieldCursor")
              .traverse { fieldCursorExpr =>
                deriveReaderRecursively[Field](using ctx.nest[Field](fieldCursorExpr))
              }
              .map { builder =>
                val readFn = builder.build[Either[ConfigReaderFailures, Field]]
                // A derived reader of an `Option` reads a missing key as `None`, like upstream's `Option` reader.
                Type[Field] match {
                  case IsOption(_) =>
                    Expr.quote(PureConfigDerivationUtils.readerFromFnReadingMissingKeys(Expr.splice(readFn)))
                  case _ => Expr.quote(PureConfigDerivationUtils.readerFromFn(Expr.splice(readFn)))
                }
              }
      }
    }
  }
}
