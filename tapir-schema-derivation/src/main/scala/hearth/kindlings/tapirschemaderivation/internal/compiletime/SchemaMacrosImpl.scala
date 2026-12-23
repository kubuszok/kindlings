package hearth.kindlings.tapirschemaderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.derivation.compiletime.ValueTypeIntegrationHints
import hearth.kindlings.jsonschemaconfigs.{JsonSchemaConfigExtension, JsonSchemaConfigs}
import hearth.kindlings.tapirschemaderivation.{KindlingsSchema, PreferSchemaConfig}
import hearth.kindlings.tapirschemaderivation.internal.runtime.TapirSchemaUtils
import sttp.tapir.{Schema, SchemaType}
import sttp.tapir.Schema.SName

trait SchemaMacrosImpl
    extends hearth.kindlings.derivation.compiletime.DerivationTimeout
    with hearth.kindlings.derivation.compiletime.UserInstances
    with TapirSchemaDerivationPolicy
    with rules.SchemaUseCachedWhenAvailableRuleImpl
    with rules.SchemaUseSelfRefWhenRecursiveRuleImpl
    with rules.SchemaUseImplicitWhenAvailableRuleImpl
    with rules.SchemaUseBuiltInSupportRuleImpl
    with rules.SchemaHandleAsOptionRuleImpl
    with rules.SchemaHandleAsMapRuleImpl
    with rules.SchemaHandleAsCollectionRuleImpl
    with rules.SchemaHandleAsTupleRuleImpl
    with rules.SchemaHandleAsValueTypeRuleImpl
    with rules.SchemaHandleAsSingletonRuleImpl
    with rules.SchemaHandleAsCaseClassRuleImpl
    with rules.SchemaHandleAsEnumRuleImpl
    with rules.SchemaDerivationPolicyRuleImpl
    with SchemaFlattenedEnumImpl {
  this: MacroCommons & StdExtensions & JsonSchemaConfigs & AnnotationSupport =>

  // $COVERAGE-OFF$
  override protected def derivationPolicyTypeClassName: String = "KindlingsSchema"
  // $COVERAGE-ON$

  override protected def derivationSettingsNamespace: String = "tapirSchemaDerivation"

  // Type helpers

  object TsTypes {
    def TapirSchemaOf[A: Type]: Type[Schema[A]] = Type.of[Schema[A]]
    def KindlingsSchemaOf[A: Type]: Type[KindlingsSchema[A]] = Type.of[KindlingsSchema[A]]
    lazy val KindlingsSchemaLogDerivation: Type[KindlingsSchema.LogDerivation] =
      Type.of[KindlingsSchema.LogDerivation]
    lazy val SNameType: Type[SName] = Type.of[SName]
    lazy val SchemaTypeUtils: Type[TapirSchemaUtils.type] = Type.of[TapirSchemaUtils.type]
    lazy val PreferSchemaConfigCtor: Type.Ctor1[PreferSchemaConfig] = Type.Ctor1.of[PreferSchemaConfig]
    lazy val AnyType: Type[Any] = Type.of[Any]
    lazy val ListAnyType: Type[List[Any]] = Type.of[List[Any]]
    lazy val StringType: Type[String] = Type.of[String]
    lazy val BooleanType: Type[Boolean] = Type.of[Boolean]
    lazy val IntType: Type[Int] = Type.of[Int]
  }

  /** `T | Null` (a Scala 3 nullable type): `T` without the `Null` member(s). `None` on Scala 2 and for other types. */
  protected def nullableUnionUnderlying[A: Type]: Option[??] = None

  // Methods to ignore during implicit search — prevents triggering expensive auto-derivation, and makes sure that
  // types which we derive structurally are handled consistently by our rules

  protected lazy val ignoredImplicits: Seq[UntypedMethod] =
    Type.of[KindlingsSchema.type].unsortedMethods.collect {
      case method if method.isImplicit => method.asUntyped
    } ++ Type.of[Schema.type].unsortedMethods.collect {
      case method if ignoredTapirImplicits(method.name) => method.asUntyped
    }

  /** Tapir's own implicits which derive the schema structurally (or delegate to auto-derivation). They are ignored, so
    * that our rules handle these types the same way whether or not their elements have an implicit Schema, and
    * consistently with the JSON library config. Built-in schemas for primitive and other leaf types (schemaForString,
    * schemaForInt, schemaForUUID, etc.) are NOT ignored, and neither are user-provided implicits for e.g. `Map[K, V]`,
    * `Option[A]` or `List[A]`.
    */
  private lazy val ignoredTapirImplicits: Set[String] = Set(
    "derivedSchema", // tapir's Magnolia auto-derivation
    "derivedEnumerationValue", // scala.Enumeration#Value - handled by the enum rule (respecting JSON config)
    "schemaForOption", // handled by the Option rule
    "schemaForArray", // handled by the collection rule
    "schemaForIterable", // handled by the collection rule
    "schemaForSet", // handled by the collection rule
    "schemaForMap", // handled by the map rule (respecting e.g. mapsAreArrays)
    "schemaForEither" // Either is encoded by the JSON libraries as a sealed hierarchy, handled by the enum rule
  )

  // Entrypoints

  def deriveSchema[A: Type]: Expr[Schema[A]] = {
    implicit val SchemaA: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]

    deriveFromCtxAndAdaptForEntrypoint[A, Schema[A]]("KindlingsSchema.derive", derivedType = None) { fromCtx =>
      fromCtx()
    }
  }

  @scala.annotation.nowarn("msg=is never used")
  def deriveKindlingsSchema[A: Type]: Expr[KindlingsSchema[A]] = {
    implicit val schemaAType: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]
    implicit val kindlingsSchemaAType: Type[KindlingsSchema[A]] = TsTypes.KindlingsSchemaOf[A]
    val selfType: Option[??] = Some(Type[A].as_??)

    deriveFromCtxAndAdaptForEntrypoint[A, KindlingsSchema[A]]("KindlingsSchema.derived", derivedType = selfType) {
      fromCtx =>
        // Only used to name type parameters when the schema itself has no name (primitives, collections, value
        // types), and such types are known at the call site - so the compile-time name is sufficient.
        val typeNameExpr: Expr[String] = Expr(Type.plainPrint[A])
        Expr.quote {
          hearth.kindlings.tapirschemaderivation.internal.runtime.TapirSchemaDerivationFactories.instance[A](
            Expr.splice(fromCtx()),
            Expr.splice(typeNameExpr)
          )
        }
    }
  }

  // Core entrypoint

  private def deriveFromCtxAndAdaptForEntrypoint[A: Type, Out: Type](macroName: String, derivedType: Option[??])(
      provideCtxAndAdapt: (() => Expr[Schema[A]]) => Expr[Out]
  ): Expr[Out] = {
    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          s"Provide an explicit type parameter, e.g.: $macroName[MyType]\n" +
          "or add a type ascription to the result variable."
      )
    Log
      .namedScope(
        s"Deriving tapir Schema for ${Type[A].prettyPrint} at: ${Environment.currentPosition.prettyPrint}"
      ) {
        MIO.scope {
          val fromCtx: () => Expr[Schema[A]] = () => {
            val cache: MLocal[ValDefsCache] = ValDefsCache.mlocal
            val inProgress: MLocal[Set[String]] =
              MLocal(Set.empty[String])(identity)((a, b) => a ++ b)
            runSafe {
              for {
                _ <- Environment.loadStandardExtensions().toMIO(allowFailures = false)
                extensionResult <- MIO(Environment.loadMacroExtensions[JsonSchemaConfigExtension])
                _ <- extensionResult.toMIO(allowFailures = true)
                jsonCfg <- MIO(resolveJsonConfig(macroName))
                ctx = SchemaCtx.from[A](jsonCfg, cache, inProgress, derivedType)
                result <- deriveSchemaRecursively[A](using ctx)
                cacheState <- cache.get
              } yield cacheState.toValDefs.use(_ => result)
            }
          }
          provideCtxAndAdapt(fromCtx)
        }
      }
      .flatTap { result =>
        Log.info(s"Derived final schema result: ${result.prettyPrint}")
      }
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogSchemaDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogSchemaDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.tapirschemaderivation.debug.logDerivationForKindlingsSchema or scalac option -Xmacro-settings:tapirSchemaDerivation.logDerivation=true"
        if (errorLogs.nonEmpty)
          s"""Macro derivation failed with the following errors:
             |$errorsRendered
             |and the following logs:
             |${hearth.kindlings.derivation.compiletime.DerivationErrorRendering.withoutAnsiCodes(errorLogs)}
             |$hint""".stripMargin
        else
          s"""Macro derivation failed with the following errors:
             |$errorsRendered
             |$hint""".stripMargin
      }
  }

  private def resolveJsonConfig(macroName: String): JsonSchemaConfig =
    JsonSchemaConfig.all match {
      case Nil =>
        Environment.reportErrorAndAbort(
          s"$macroName: No JSON library configuration found in implicit scope.\n" +
            "KindlingsSchema requires a circe Configuration or jsoniter JsoniterConfig " +
            "to ensure the schema matches JSON encoding.\n" +
            "Add e.g.: implicit val config: Configuration = Configuration.default"
        )
      case List(single) => single
      case multiple     =>
        // Multiple configs found — try to disambiguate using PreferSchemaConfig[X].
        // Build the search type fresh from the CURRENT expansion context using
        // provider.freshConfigType(this) which recomputes UntypedType without caching.
        // Try scalac setting first: -Xmacro-settings:tapirSchemaDerivation.preferConfig=circe
        // Then fall back to implicit PreferSchemaConfig[X]
        val preferredLib = for {
          data <- Environment.typedSettings.toOption
          moduleSettings <- data.get(derivationSettingsNamespace)
          preferData <- moduleSettings.get("preferConfig")
          libName <- preferData.asString
        } yield libName
        val ctor = TsTypes.PreferSchemaConfigCtor
        val byImplicit = multiple.filter { provider =>
          val freshCfgType = provider.freshConfigType(this)
          val cfgExistential = UntypedType.as_??(freshCfgType)
          import cfgExistential.Underlying as CfgT
          implicit val pscType: Type[PreferSchemaConfig[CfgT]] = ctor[CfgT]
          Expr.summonImplicit[PreferSchemaConfig[CfgT]].isDefined
        }
        val preferred =
          if (byImplicit.nonEmpty) byImplicit
          else
            preferredLib match {
              case Some(libName) => multiple.filter(_.libraryName == libName)
              case None          => Nil
            }
        preferred match {
          case List(single) => single
          case Nil          =>
            Environment.reportErrorAndAbort(
              PreferSchemaConfigHint.multipleConfigurations(
                macroName,
                derivationSettingsNamespace,
                multiple.map(p => PreferSchemaConfigHint.Found(p.libraryName, p.configClassName))
              )
            )
          case tooMany =>
            val libs = tooMany.map(_.libraryName).mkString(", ")
            Environment.reportErrorAndAbort(
              s"$macroName: Multiple PreferSchemaConfig instances found for: $libs.\n" +
                "Only one PreferSchemaConfig should be in implicit scope."
            )
        }
    }

  private def shouldWeLogSchemaDerivation: Boolean = {
    implicit val LogDerivation: Type[KindlingsSchema.LogDerivation] = TsTypes.KindlingsSchemaLogDerivation
    def logDerivationImported = Expr.summonImplicit[KindlingsSchema.LogDerivation].isDefined

    def logDerivationSetGlobally = (for {
      data <- Environment.typedSettings.toOption
      tapirSchemaDerivation <- data.get("tapirSchemaDerivation")
      shouldLog <- tapirSchemaDerivation.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)

    logDerivationImported || logDerivationSetGlobally
  }

  // Schema context and rules

  final case class SchemaCtx[A](
      tpe: Type[A],
      jsonCfg: JsonSchemaConfig,
      cache: MLocal[ValDefsCache],
      inProgress: MLocal[Set[String]],
      derivedType: Option[??]
  ) {
    // `plainPrint`, never `prettyPrint`: the ANSI colors of `prettyPrint` depend on how the type was written/read (e.g.
    // the macro call site vs a field of a type read from the classpath), so the recursion would not be detected.
    def cacheKey: String = s"tapir-schema-for-${tpe.plainPrint}"

    def nest[B: Type]: SchemaCtx[B] = SchemaCtx(
      tpe = Type[B],
      jsonCfg = jsonCfg,
      cache = cache,
      inProgress = inProgress,
      derivedType = derivedType
    )
  }
  object SchemaCtx {
    def from[A: Type](
        jsonCfg: JsonSchemaConfig,
        cache: MLocal[ValDefsCache],
        inProgress: MLocal[Set[String]],
        derivedType: Option[??]
    ): SchemaCtx[A] =
      SchemaCtx(
        tpe = Type[A],
        jsonCfg = jsonCfg,
        cache = cache,
        inProgress = inProgress,
        derivedType = derivedType
      )
  }

  def sctx[A](implicit A: SchemaCtx[A]): SchemaCtx[A] = A

  implicit def currentSchemaValueType[A: SchemaCtx]: Type[A] = sctx.tpe

  abstract class SchemaDerivationRule(val name: String) extends Rule {
    def apply[A: SchemaCtx]: MIO[Rule.Applicability[Expr[Schema[A]]]]
  }

  def deriveSchemaRecursively[A: SchemaCtx]: MIO[Expr[Schema[A]]] = {
    implicit val SchemaA: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]
    sctx.cache.get0Ary[Schema[A]](sctx.cacheKey).flatMap {
      case Some(cached) =>
        Log.info(s"Using cached Schema for ${Type[A].prettyPrint}") >>
          MIO.pure(cached)
      case None =>
        deriveSchemaRecursivelyViaRules[A]
    }
  }

  private def deriveSchemaRecursivelyViaRules[A: SchemaCtx]: MIO[Expr[Schema[A]]] =
    applySchemaRules[A](
      Rules(
        SchemaUseSelfRefWhenRecursiveRule,
        SchemaUseImplicitWhenAvailableRule,
        SchemaUseBuiltInSupportRule,
        SchemaDerivationPolicyRule,
        SchemaHandleAsOptionRule,
        SchemaHandleAsMapRule,
        SchemaHandleAsCollectionRule,
        SchemaHandleAsTupleRule,
        SchemaHandleAsValueTypeRule,
        SchemaHandleAsSingletonRule,
        SchemaHandleAsCaseClassRule,
        SchemaHandleAsEnumRule
      )
    )

  /** The schema of one of `cases`. A remainder is described as a class which is not sealed. */
  protected def deriveSchemaOfCase[A, C: SchemaCtx](cases: Enum.Cases[A]): MIO[Expr[Schema[C]]] = {
    implicit val SchemaC: Type[Schema[C]] = TsTypes.TapirSchemaOf[C]
    if (!isRemainderOf[A, C](cases)) deriveSchemaRecursively[C]
    else
      sctx.cache.get0Ary[Schema[C]](sctx.cacheKey).flatMap {
        case Some(cached) => MIO.pure(cached)
        case None         =>
          applySchemaRules[C](
            Rules(
              SchemaUseSelfRefWhenRecursiveRule,
              SchemaUseImplicitWhenAvailableRule,
              SchemaHandleAsSingletonRule,
              SchemaHandleAsCaseClassRule
            )
          )
      }
  }

  private def applySchemaRules[A: SchemaCtx](rules: Rules[SchemaDerivationRule]): MIO[Expr[Schema[A]]] =
    Log.namedScope(s"deriveSchemaRecursively[${Type[A].prettyPrint}]") {
      rules(_[A]).flatMap {
        case Right(result) =>
          Log.info(s"Derived Schema for ${Type[A].prettyPrint}: ${result.prettyPrint}") >>
            MIO.pure(result)
        case Left(reasons) =>
          val reasonsStrings = reasons.toListMap
            // .removed(SchemaUseCachedWhenAvailableRule)
            .view.map { case (rule, reasonList) =>
              if (reasonList.isEmpty) s"The rule ${rule.name} was not applicable"
              else
                s" - The rule ${rule.name} was not applicable, for the following reasons: ${reasonList.mkString(", ")}"
            }.toList
          MIO.fail(
            new Exception(
              s"Cannot derive tapir Schema for ${Type[A].prettyPrint}: " +
                s"no implicit Schema[T] found and type is not a singleton, case class, sealed trait/enum, Option, collection, or map" +
                ValueTypeIntegrationHints.hint(this)(Type[A]) + ".\n" +
                reasonsStrings.mkString("\n")
            )
          )
      }
    }

  // Cache operations

  protected def cacheKey[A: Type]: String =
    s"tapir-schema-for-${Type[A].plainPrint}"

  private def cacheName[A: Type]: String =
    s"tapirSchema_${Type[A].shortName}"

  protected def setCachedAndGet[A: Type](
      cache: MLocal[ValDefsCache],
      instance: Expr[Schema[A]]
  ): MIO[Expr[Schema[A]]] = {
    val key = cacheKey[A]
    val name = cacheName[A]
    implicit val SchemaA: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]
    cache.get0Ary[Schema[A]](key).flatMap {
      case Some(ref) => MIO.pure(ref) // already cached
      case None      =>
        cache.buildCachedWith(key, ValDefBuilder.ofLazy[Schema[A]](name))(_ => instance) >>
          cache.get0Ary[Schema[A]](key).flatMap {
            case Some(ref) => MIO.pure(ref)
            case None      => MIO.pure(instance) // fallback, should not happen
          }
    }
  }

  // Singleton derivation (case object / val — product schema with no fields)

  @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
  protected def deriveSingletonSchema[A: SchemaCtx]: MIO[Expr[Schema[A]]] = {
    implicit val SchemaA: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]
    implicit val SNameT: Type[SName] = TsTypes.SNameType
    implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils

    val sNameExpr = computeSNameExpr[A](sctx.derivedType)
    val typeAnnsExpr: Expr[List[Any]] = productTypeAnnotationsExpr[A]

    val rawSchemaExpr = Expr.quote {
      TapirSchemaUtils.productSchema[A](Expr.splice(sNameExpr), TapirSchemaUtils.emptyFieldList[A])
    }
    val schemaExpr = Expr.quote {
      TapirSchemaUtils.enrichSchema[A](Expr.splice(rawSchemaExpr), Expr.splice(typeAnnsExpr))
    }
    setCachedAndGet[A](sctx.cache, schemaExpr)
  }

  // Case class derivation

  protected def deriveCaseClassSchema[A: SchemaCtx](cc: CaseClass[A]): MIO[Expr[Schema[A]]] =
    buildCaseClassSchema[A](cc).flatMap(setCachedAndGet[A](sctx.cache, _))

  /** The product schema of a case class (not cached). */
  @scala.annotation.nowarn("msg=is never used")
  protected def buildCaseClassSchema[A: SchemaCtx](cc: CaseClass[A]): MIO[Expr[Schema[A]]] = {
    implicit val SchemaA: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]
    implicit val SNameT: Type[SName] = TsTypes.SNameType
    implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils

    val paramsList = cc.primaryConstructor.totalParameters.flatten.toList
    val activeParams = paramsList.filterNot { case (_, p) => sctx.jsonCfg.isTransientField(p) }
    val sNameExpr = computeSNameExpr[A](sctx.derivedType)

    // Derive field schemas
    val fieldsResult: MIO[List[Expr[SchemaType.SProductField[A]]]] =
      activeParams.foldLeft(MIO.pure(List.empty[Expr[SchemaType.SProductField[A]]])) { case (acc, (fName, param)) =>
        acc.flatMap { results =>
          deriveFieldExpr[A](fName, param).map(results :+ _)
        }
      }

    val typeAnnsExpr: Expr[List[Any]] = productTypeAnnotationsExpr[A]

    for {
      fieldExprs <- fieldsResult
      fieldsListExpr = listOf[SchemaType.SProductField[A]](fieldExprs)(using Type.of[SchemaType.SProductField[A]])
      rawSchemaExpr = Expr.quote {
        TapirSchemaUtils.productSchema[A](Expr.splice(sNameExpr), Expr.splice(fieldsListExpr))
      }
    } yield Expr.quote {
      TapirSchemaUtils.enrichSchema[A](Expr.splice(rawSchemaExpr), Expr.splice(typeAnnsExpr))
    }
  }

  @scala.annotation.nowarn("msg=is never used")
  private def deriveFieldExpr[A: SchemaCtx](
      fieldName: String,
      param: Parameter
  ): MIO[Expr[SchemaType.SProductField[A]]] = {
    import param.tpe.Underlying as Field
    implicit val anyType: Type[Any] = TsTypes.AnyType
    implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils

    val fieldIndex = param.index
    val encodedNameExpr: Expr[String] = sctx.jsonCfg.resolveFieldName(param, fieldName)
    val annsExpr: Expr[List[Any]] = fieldAnnotationsExpr[A](fieldName, param)

    // Compile-time type checks for field enrichment (C5, C6, C8)
    val isNumeric: Boolean = isNumericFieldType[Field]
    // `T | Null` (Scala 3), when the JSON library never requires it: the optional, nullable schema of `T`
    val nullableUnderlying: Option[??] =
      if (sctx.jsonCfg.nullableFieldsAreOptional) nullableUnionUnderlying[Field] else None
    val mayBeAbsentExpr: Option[Expr[Boolean]] =
      if (nullableUnderlying.isDefined) None else fieldMayBeAbsent[Field](sctx.jsonCfg, param.hasDefault)

    val fieldSchemaMIO: MIO[Expr[Schema[Any]]] = nullableUnderlying match {
      case Some(underlying) =>
        import underlying.Underlying as NonNull
        deriveSchemaRecursively[NonNull](using sctx.nest[NonNull]).map { nonNullSchema =>
          Expr.quote(TapirSchemaUtils.nullableSchema[NonNull](Expr.splice(nonNullSchema)))
        }
      case None =>
        deriveSchemaRecursively[Field](using sctx.nest[Field]).map { fieldSchema =>
          Expr.quote(Expr.splice(fieldSchema).asInstanceOf[Schema[Any]])
        }
    }

    for {
      // Start with the field schema as Schema[Any]
      baseSchemaExpr <- fieldSchemaMIO
    } yield {

      // C5 + C6: a field is optional exactly when the JSON library's decoder accepts it missing (see fieldMayBeAbsent)
      val afterEmpty = mayBeAbsentExpr match {
        case Some(flag) =>
          Expr.quote(TapirSchemaUtils.setFieldOptional(Expr.splice(baseSchemaExpr), Expr.splice(flag)))
        case None => baseSchemaExpr
      }

      // C8: numericFieldsAsStrings — add "string" format to numeric fields
      val enrichedSchemaExpr = if (isNumeric) {
        val flag = sctx.jsonCfg.numericFieldsAsStrings
        Expr.quote(TapirSchemaUtils.markFieldStringFormat(Expr.splice(afterEmpty), Expr.splice(flag)))
      } else afterEmpty

      Expr.quote {
        TapirSchemaUtils.productFieldWithAnnotations[A](
          Expr.splice(Expr(fieldName)),
          Expr.splice(encodedNameExpr),
          Expr.splice(enrichedSchemaExpr),
          Expr.splice(Expr(fieldIndex)),
          Expr.splice(annsExpr)
        )
      }
    }
  }

  /** Whether the JSON library's decoder accepts a field of type `F` missing from the JSON object, when the field's
    * schema should follow the config rather than its own `isOptional`:
    *
    *   - `Option`s: `None` - their schema is always optional (every decoder reads an absent `Option` as `None`);
    *   - fields with a default value: [[JsonSchemaConfig.fieldsWithDefaultsAreOptional]], or, for a collection/map that
    *     can be empty, also [[JsonSchemaConfig.emptyFieldsAreOptional]];
    *   - collections/maps that can be empty (not `String`, not `::`, not one built with a smart constructor, like cats'
    *     `NonEmptyList`): [[JsonSchemaConfig.emptyFieldsAreOptional]];
    *   - collections that cannot be empty: required (`false`), unless they have a default value (see above);
    *   - any other field: `None` (its schema decides, e.g. a user-provided one).
    */
  private def fieldMayBeAbsent[F: Type](jsonCfg: JsonSchemaConfig, hasDefault: Boolean): Option[Expr[Boolean]] = {
    val isOption = Type[F] match {
      case IsOption(_) => true
      case _           => false
    }
    val emptiable = collectionCanBeEmpty[F]
    if (isOption || (!hasDefault && emptiable.isEmpty)) None
    else {
      val conditions: List[Expr[Boolean]] =
        (if (hasDefault) List(jsonCfg.fieldsWithDefaultsAreOptional) else Nil) ++
          (if (emptiable.contains(true)) List(jsonCfg.emptyFieldsAreOptional) else Nil)
      conditions match {
        case Nil           => Some(Expr(false))
        case single :: Nil => Some(single)
        case first :: rest =>
          Some(rest.foldLeft(first)((acc, next) => Expr.quote(Expr.splice(acc) || Expr.splice(next))))
      }
    }
  }

  /** For a collection or map type (not `String`): whether it has an empty value, i.e. whether a decoder can read it
    * from `[]`/`{}` (or fill it in for an absent field). Collections built with a smart constructor that can fail
    * (Hearth's `CtorLikeOf.Either*`, e.g. cats' `NonEmptyList`) and `::` cannot be empty. `None` for other types.
    */
  protected def collectionCanBeEmpty[F: Type]: Option[Boolean] =
    if (Type[F] =:= TsTypes.StringType.asInstanceOf[Type[F]]) None
    else
      Type[F] match {
        case IsCollection(isCollection) => Some(canBeEmpty[F, isCollection.Underlying](isCollection.value))
        case _                          => None
      }

  /** Whether the collection (or map) `C` has an empty value: it is not `::` and it is built with a plain constructor
    * (not one returning an `Either`, which signals that construction can fail, like cats' `NonEmptyList`'s).
    */
  protected def canBeEmpty[C: Type, Item](isCollection: IsCollectionOf[C, Item]): Boolean = {
    val plainCtor = isCollection.build match {
      case _: CtorLikeOf.PlainValue[?, ?] => true
      case _                              => false
    }
    plainCtor && !(Type[C] <:< Type.of[scala.collection.immutable.::[Any]])
  }

  /** For a collection (or map) `C` that cannot be empty (see [[canBeEmpty]]): `schema` made required, with
    * `Validator.minSize(1)` (`minItems: 1`), as in tapir-cats. Otherwise `schema` unchanged.
    */
  @scala.annotation.nowarn("msg=is never used")
  protected def nonEmptyIfNeeded[C: Type, Item: Type](
      isCollection: IsCollectionOf[C, Item],
      schema: Expr[Schema[C]]
  ): Expr[Schema[C]] =
    if (canBeEmpty[C, Item](isCollection)) schema
    else {
      implicit val anyT: Type[Any] = TsTypes.AnyType
      implicit val SchemaC: Type[Schema[C]] = TsTypes.TapirSchemaOf[C]
      implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils
      val toIterable: Expr[Any => Iterable[Any]] = Expr.quote { (value: Any) =>
        Expr.splice(isCollection.asIterable(Expr.quote(value.asInstanceOf[C]))).asInstanceOf[Iterable[Any]]
      }
      Expr.quote {
        TapirSchemaUtils
          .nonEmptyCollectionSchema(Expr.splice(schema).asInstanceOf[Schema[Any]], Expr.splice(toIterable))
          .asInstanceOf[Schema[C]]
      }
    }

  /** Check if a type is a numeric primitive or BigDecimal/BigInt at compile time. Uses `plainPrint` (not `prettyPrint`)
    * to avoid ANSI color codes on Scala 2.
    */
  private def isNumericFieldType[F: Type]: Boolean = {
    val pp = Type.plainPrint[F]
    Set(
      "Int",
      "Long",
      "Double",
      "Float",
      "Short",
      "Byte",
      "BigDecimal",
      "BigInt",
      "scala.Int",
      "scala.Long",
      "scala.Double",
      "scala.Float",
      "scala.Short",
      "scala.Byte",
      "scala.math.BigDecimal",
      "scala.math.BigInt",
      "scala.BigDecimal",
      "scala.BigInt"
    ).contains(pp)
  }

  // Enumeration entrypoint (no JSON config needed)

  @scala.annotation.nowarn("msg=is never used")
  def deriveEnumeration[A: Type]: Expr[Schema[A]] = {
    implicit val SchemaA: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]
    implicit val SNameT: Type[SName] = TsTypes.SNameType
    implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils
    implicit val stringT: Type[String] = TsTypes.StringType

    val macroName = "KindlingsSchema.derivedEnumeration"

    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          s"Provide an explicit type parameter, e.g.: $macroName[MyType]\n" +
          "or add a type ascription to the result variable."
      )

    // Validate A is a sealed trait/enum
    val e: Enum[A] = Enum.parse[A].toEither match {
      case Right(e)     => e
      case Left(reason) =>
        Environment.reportErrorAndAbort(
          s"$macroName: ${Type[A].prettyPrint} is not a sealed trait or enum.\n" +
            s"Reason: $reason"
        )
    }

    val children = directSubtypesOf(e)

    // Verify all children are singletons
    val nonSingletons = children.collect { case (childName, child) =>
      import child.Underlying as ChildType
      SingletonValue.parse[ChildType].toEither match {
        case Left(_)  => Some(childName)
        case Right(_) => None
      }
    }.flatten

    if (nonSingletons.nonEmpty)
      Environment.reportErrorAndAbort(
        s"$macroName: ${Type[A].prettyPrint} has non-singleton children: ${nonSingletons.mkString(", ")}.\n" +
          "derivedEnumeration only supports sealed traits/enums where all children are case objects."
      )

    val sNameExpr = computeSNameExpr[A](derivedType = None)
    val typeAnnsExpr: Expr[List[Any]] = typeAnnotationsExpr[A]

    // Build singleton values list
    val singletonValuesExpr: Expr[List[A]] = listOf[A](children.map { case (_, child) =>
      import child.Underlying as ChildType
      val sv = SingletonValue.parse[ChildType].toEither.toOption.get
      Expr.quote(Expr.splice(sv.singletonExpr).asInstanceOf[A])
    })

    // Build names list (using plain child names, no JSON config transform)
    val namesListExpr: Expr[List[String]] = listOf[String](children.map { case (childName, _) => Expr(childName) })

    val validatorNameExpr = enumerationValidatorNameExpr[A]
    val rawSchemaExpr = Expr.quote {
      TapirSchemaUtils.stringEnumSchemaNamed[A](
        Expr.splice(sNameExpr),
        Expr.splice(validatorNameExpr),
        Expr.splice(singletonValuesExpr),
        Expr.splice(namesListExpr)
      )
    }

    Expr.quote {
      TapirSchemaUtils.enrichSchema[A](Expr.splice(rawSchemaExpr), Expr.splice(typeAnnsExpr))
    }
  }

  @scala.annotation.nowarn("msg=is never used")
  def deriveKindlingsSchemaEnumeration[A: Type]: Expr[KindlingsSchema[A]] = {
    implicit val schemaAType: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]
    implicit val kindlingsSchemaAType: Type[KindlingsSchema[A]] = TsTypes.KindlingsSchemaOf[A]

    val schemaExpr = deriveEnumeration[A]
    Expr.quote {
      hearth.kindlings.tapirschemaderivation.internal.runtime.TapirSchemaDerivationFactories.instance[A](
        Expr.splice(schemaExpr)
      )
    }
  }

  // Enum / sealed trait derivation

  /** Java enums (including Scala 3 enums extending `java.lang.Enum`) and `scala.Enumeration`s. */
  private def isValueEnum[A: Type]: Boolean =
    Type[A].isEnumeration || Type[A].isJavaEnum || Type[A] <:< Type.of[java.lang.Enum[?]]

  private def booleansListExpr(values: List[Boolean]): Expr[List[Boolean]] = {
    @scala.annotation.nowarn("msg=is never used")
    implicit val booleanT: Type[Boolean] = TsTypes.BooleanType
    listOf[Boolean](values.map(v => Expr(v)))
  }

  @scala.annotation.nowarn("msg=is never used")
  protected def deriveEnumSchema[A: SchemaCtx](e: Enum[A]): MIO[Expr[Schema[A]]] =
    // Intermediate sealed hierarchies with their own JSON-library instance (circe) need the runtime dispatch of the
    // flattened path; plain leaf flattening, string singletons and value enums are handled by the direct path.
    if (
      flattensNestedSubtypesOf[A](sctx.jsonCfg) &&
      flattenedSubtypes(e, sctx.jsonCfg).exists(_.isInstanceOf[SubtypeEntry.Intermediate])
    )
      deriveFlattenedEnumSchema[A](e)(computeSNameExpr[A](sctx.derivedType), typeAnnotationsExpr[A])
    else deriveEnumSchemaOfDirectChildren[A](e)

  @scala.annotation.nowarn("msg=is never used")
  private def deriveEnumSchemaOfDirectChildren[A: SchemaCtx](e: Enum[A]): MIO[Expr[Schema[A]]] = {
    implicit val SchemaA: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]
    implicit val SNameT: Type[SName] = TsTypes.SNameType
    implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils
    implicit val stringT: Type[String] = TsTypes.StringType

    val sNameExpr = computeSNameExpr[A](sctx.derivedType)
    val discriminatorExpr: Expr[Option[String]] = sctx.jsonCfg.discriminatorFieldName
    val enumAsStringsExpr: Expr[Boolean] = sctx.jsonCfg.enumAsStrings
    // Nested sealed hierarchies are flattened to their leaves when the JSON library encodes only the leaves.
    val children: List[(String, ??<:[A])] =
      if (sctx.jsonCfg.flattensNestedSubtypes)
        leafSubtypesOf(e)
      else directSubtypesOf(e)
    // circe writes a non-object child as `{"Name": value}` even with a discriminator
    val wrapNonObjects: Boolean = sctx.jsonCfg.wrapsNonObjectSubtypesWithDiscriminator
    val typeAnnsExpr: Expr[List[Any]] = typeAnnotationsExpr[A]

    // Build resolved constructor names for discriminator mapping (C3)
    val resolvedNamesListExpr: Expr[List[String]] = listOf[String](children.map { case (childName, child) =>
      import child.Underlying as ChildType
      sctx.jsonCfg.resolveSubtypeName[A, ChildType](childName)
    })

    val singletonFlags: List[Boolean] = children.map { case (_, child) =>
      import child.Underlying as ChildType
      SingletonValue.parse[ChildType].toEither.isRight
    }
    // Check at compile time if all children are singletons (C4 — stringEnumSchema)
    val allSingletons: Boolean = singletonFlags.forall(identity)
    val singletonFlagsExpr: Expr[List[Boolean]] = booleansListExpr(singletonFlags)
    val singletonsAsStringsExpr: Expr[Boolean] = sctx.jsonCfg.singletonSubtypesAsStrings
    val wrappedExpr: Expr[Boolean] = sctx.jsonCfg.wrapsSubtypesWithoutDiscriminator

    // Build singleton values list for stringEnumSchema (only when all children are singletons)
    val singletonValuesOpt: Option[Expr[List[A]]] = if (allSingletons) {
      Some(listOf[A](children.map { case (_, child) =>
        import child.Underlying as ChildType
        val sv = SingletonValue.parse[ChildType].toEither.toOption.get
        Expr.quote(Expr.splice(sv.singletonExpr).asInstanceOf[A])
      }))
    } else None

    // Derive schemas for each child, casting to Schema[Any] inside the quote
    // because Schema is invariant and we need a homogeneous list
    val leafCases = leafCasesOf(e) // computed once: it flattens the whole hierarchy
    val childSchemasResult: MIO[List[Expr[Schema[Any]]]] =
      children.foldLeft(MIO.pure(List.empty[Expr[Schema[Any]]])) { case (acc, (_, child)) =>
        acc.flatMap { results =>
          import child.Underlying as ChildType
          deriveSchemaOfCase[A, ChildType](leafCases)(using sctx.nest[ChildType]).map { childSchemaExpr =>
            results :+ childSchemaExpr.asInstanceOf[Expr[Schema[Any]]]
          }
        }
      }

    // Chooses the subtype of a value by a pattern match (SCoproduct.subtypeSchema, used by Schema.applyValidation);
    // union types (whose members may need a user-provided TypeTest) are matched by their subtypes' names.
    val childTypes: List[??] = children.map { case (_, child) => child.Underlying.as_?? }
    val subtypeIndexFn: Option[Expr[A => Int]] =
      if (Type[A].isUnionType) None
      else
        Some(Expr.quote { (value: A) =>
          Expr.splice(subtypeIndexExpr[A](Expr.quote(value), childTypes))
        })
    val validatorNameExpr = enumerationValidatorNameExpr[A]

    for {
      childSchemaExprs <- childSchemasResult
      // Build subtypes list
      subtypesListExpr = listOf[Schema[Any]](childSchemaExprs.map { schemaExpr =>
        Expr.quote(Expr.splice(schemaExpr).asInstanceOf[Schema[Any]])
      })(Type.of[Schema[Any]])
      coproductExpr = subtypeIndexFn match {
        case Some(subtypeIndex) =>
          Expr.quote {
            TapirSchemaUtils.coproductSchemaWithSubtypeIndex[A](
              Expr.splice(sNameExpr),
              Expr.splice(subtypesListExpr),
              Expr.splice(discriminatorExpr),
              Expr.splice(resolvedNamesListExpr),
              Expr.splice(singletonFlagsExpr),
              Expr.splice(singletonsAsStringsExpr),
              Expr.splice(wrappedExpr),
              Expr.splice(Expr(wrapNonObjects)),
              Expr.splice(subtypeIndex)
            )
          }
        case None =>
          Expr.quote {
            TapirSchemaUtils.coproductSchemaWithEncoding[A](
              Expr.splice(sNameExpr),
              Expr.splice(subtypesListExpr),
              Expr.splice(discriminatorExpr),
              Expr.splice(resolvedNamesListExpr),
              Expr.splice(singletonFlagsExpr),
              Expr.splice(singletonsAsStringsExpr),
              Expr.splice(wrappedExpr),
              Expr.splice(Expr(wrapNonObjects))
            )
          }
      }
      rawSchemaExpr = singletonValuesOpt match {
        // Java enum / scala.Enumeration values — at runtime, branch on valueEnumsAsStrings (and Enumeration ids)
        case Some(singletonValuesExpr) if isValueEnum[A] =>
          val asIdsExpr: Expr[Boolean] =
            if (Type[A].isEnumeration) sctx.jsonCfg.enumerationValuesAsIds else Expr(false)
          val asStringsExpr: Expr[Boolean] = sctx.jsonCfg.valueEnumsAsStrings
          Expr.quote {
            if (Expr.splice(asIdsExpr))
              TapirSchemaUtils.enumerationIdSchemaNamed[A](
                Expr.splice(sNameExpr),
                Expr.splice(validatorNameExpr),
                Expr.splice(singletonValuesExpr)
              )
            else if (Expr.splice(asStringsExpr))
              TapirSchemaUtils.stringEnumSchemaNamed[A](
                Expr.splice(sNameExpr),
                Expr.splice(validatorNameExpr),
                Expr.splice(singletonValuesExpr),
                Expr.splice(resolvedNamesListExpr)
              )
            else Expr.splice(coproductExpr)
          }
        // All children are singletons — at runtime, branch on enumAsStrings
        case Some(singletonValuesExpr) =>
          Expr.quote {
            if (Expr.splice(enumAsStringsExpr))
              TapirSchemaUtils.stringEnumSchemaNamed[A](
                Expr.splice(sNameExpr),
                Expr.splice(validatorNameExpr),
                Expr.splice(singletonValuesExpr),
                Expr.splice(resolvedNamesListExpr)
              )
            else Expr.splice(coproductExpr)
          }
        // Not all singletons — always coproduct
        case None => coproductExpr
      }
      schemaExpr = Expr.quote {
        TapirSchemaUtils.enrichSchema[A](Expr.splice(rawSchemaExpr), Expr.splice(typeAnnsExpr))
      }
      result <- setCachedAndGet[A](sctx.cache, schemaExpr)
    } yield result
  }

  // Nested Option derivation

  /** The schema of `O`, an `Option` nested directly in an `Option`: when the JSON library encodes it as an ADT (see
    * `JsonSchemaConfig.nestedOptionsAsAdts`), a coproduct of `Some` and `None` (whose value is again in a nested
    * position when it is an `Option`), otherwise an `Option` schema.
    */
  @scala.annotation.nowarn("msg=is never used")
  protected def deriveNestedOptionSchema[O: SchemaCtx](encoding: NestedOptionEncoding): MIO[Expr[Schema[O]]] = {
    implicit val SchemaO: Type[Schema[O]] = TsTypes.TapirSchemaOf[O]
    implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils
    implicit val stringT: Type[String] = TsTypes.StringType
    Type[O] match {
      case IsOption(isOption) =>
        import isOption.Underlying as Value
        val valueSchemaMIO: MIO[Expr[Schema[Value]]] = Type[Value] match {
          case IsOption(_) => deriveNestedOptionSchema[Value](encoding)(using sctx.nest[Value])
          case _           => deriveSchemaRecursively[Value](using sctx.nest[Value])
        }
        valueSchemaMIO.map { valueSchema =>
          val discriminatorExpr = sctx.jsonCfg.discriminatorFieldName
          val singletonsAsStringsExpr = sctx.jsonCfg.singletonSubtypesAsStrings
          val wrappedExpr = sctx.jsonCfg.wrapsSubtypesWithoutDiscriminator
          val valueTypeName: Expr[String] = Expr(Type.plainPrint[Value])
          Expr.quote {
            if (Expr.splice(encoding.enabled))
              TapirSchemaUtils
                .nestedOptionAdtSchema[Value](
                  Expr.splice(valueSchema),
                  Expr.splice(valueTypeName),
                  Expr.splice(encoding.someName),
                  Expr.splice(encoding.noneName),
                  Expr.splice(encoding.valueFieldName),
                  Expr.splice(discriminatorExpr),
                  Expr.splice(singletonsAsStringsExpr),
                  Expr.splice(wrappedExpr)
                )
                .asInstanceOf[Schema[O]]
            else TapirSchemaUtils.optionSchema[Value](Expr.splice(valueSchema)).asInstanceOf[Schema[O]]
          }
        }
      case _ => deriveSchemaRecursively[O]
    }
  }

  // Tuple derivation

  /** A tuple encoded as a JSON array (see `JsonSchemaConfig.tuplesAsArrays`). */
  @scala.annotation.nowarn("msg=is never used")
  protected def deriveTupleSchema[A: SchemaCtx](cc: CaseClass[A]): MIO[Expr[Schema[A]]] = {
    implicit val SchemaA: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]
    implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils
    cc.primaryConstructor.totalParameters.flatten.toList
      .foldLeft(MIO.pure(List.empty[Expr[Schema[Any]]])) { case (acc, (_, param)) =>
        import param.tpe.Underlying as Element
        acc.flatMap { results =>
          deriveSchemaRecursively[Element](using sctx.nest[Element]).map { elementSchema =>
            results :+ elementSchema.asInstanceOf[Expr[Schema[Any]]]
          }
        }
      }
      .map { elementSchemas =>
        val elementsExpr = listOf[Schema[Any]](elementSchemas.map { schemaExpr =>
          Expr.quote(Expr.splice(schemaExpr).asInstanceOf[Schema[Any]])
        })(using Type.of[Schema[Any]])
        Expr.quote(TapirSchemaUtils.tupleSchema[A](Expr.splice(elementsExpr)))
      }
  }

  // SName computation

  @scala.annotation.nowarn("msg=is never used")
  protected def computeSNameExpr[A: Type](derivedType: Option[??]): Expr[SName] = {
    implicit val SNameT: Type[SName] = TsTypes.SNameType
    implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils
    val fullNameExpr: Expr[String] = (enumerationObjectName[A] orElse unionTypeName[A]) match {
      case Some(name) => Expr(name)
      case None       => computeFullNameExpr[A](derivedType)
    }
    val parsed = Expr.quote(TapirSchemaUtils.parseSName(Expr.splice(fullNameExpr)))
    // As tapir: `@encodedName` on the type (not inherited) replaces its name, without type parameters
    val encodedNames = ownTypeAnnotations[A].filter(ann => annotationClass(ann) == EncodedNameAnnotation)
    if (encodedNames.isEmpty) parsed
    else {
      val annsExpr = collectAnnotationsExpr(encodedNames.map(_.asUntyped))
      Expr.quote(TapirSchemaUtils.sNameWithEncodedName(Expr.splice(parsed), Expr.splice(annsExpr)))
    }
  }

  /** The name tapir's `Validator.derivedEnumeration` / `Schema.derivedEnumerationValue` give the enumeration validator:
    * the type's full name (the `scala.Enumeration` object's for its values), never `@encodedName`.
    */
  @scala.annotation.nowarn("msg=is never used")
  protected def enumerationValidatorNameExpr[A: Type]: Expr[SName] = {
    implicit val SNameT: Type[SName] = TsTypes.SNameType
    implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils
    val fullNameExpr: Expr[String] = enumerationObjectName[A] match {
      case Some(objectName) => Expr(objectName)
      case None             => computeFullNameExpr[A](derivedType = None)
    }
    Expr.quote(TapirSchemaUtils.parseSName(Expr.splice(fullNameExpr)))
  }

  /** For a value of a `scala.Enumeration` (`Obj.Value`): the type of the enumeration object (`Obj.type`), which tapir
    * names the schema after and reads the annotations of. Platform-specific, `None` otherwise.
    */
  protected def enumerationObjectOf[A: Type]: Option[??] = None

  private def enumerationObjectName[A: Type]: Option[String] =
    if (Type[A].isEnumeration) enumerationObjectOf[A].map { obj =>
      Type.plainPrint(using obj.Underlying).stripSuffix(".type")
    }
    else None

  /** A Scala 3 union type is named like tapir's `Schema.derivedUnion` does: its members' full names joined with `_or_`
    * (`java.lang.String_or_scala.Int`).
    */
  private def unionTypeName[A: Type]: Option[String] =
    if (!Type[A].isUnionType) None
    else
      Enum.parse[A].toOption.map { e =>
        e.directChildren.toList.map { case (_, member) => Type.plainPrint(using member.Underlying) }.mkString("_or_")
      }

  /** Where the annotations of `A`'s schema are read from: `A`, or the enumeration object for its values. */
  private def annotationSourceOf[A: Type]: ?? =
    (if (Type[A].isEnumeration) enumerationObjectOf[A] else None).getOrElse(Type[A].as_??)

  /** The index of the subtype of `value` among `leaves` (the subtypes of the coproduct schema of `B`, disjoint and
    * covering `B`): a flat `match` with one case per leaf - a value match for Scala 3 parameterless enum cases and Java
    * enum values, a type match otherwise.
    */
  protected def subtypeIndexExpr[B: Type](value: Expr[B], leaves: List[??]): Expr[Int] = {
    implicit val IntT: Type[Int] = TsTypes.IntType
    val cases = leaves.zipWithIndex.map { case (leaf, index) =>
      import leaf.Underlying as L
      val matchCase: MatchCase[Expr[L]] =
        if (Type.isVal[L] && !Type.isObject[L])
          Expr.singletonOf[L] match {
            case Some(singleton) => MatchCase.eqValue[L](singleton)
            case None            => MatchCase.typeMatch[L]()
          }
        else MatchCase.typeMatch[L]()
      MatchCaseTraverse.map(matchCase)(_ => Expr(index))
    }
    cases match {
      case head :: tail => value.matchOn[Int](head, tail*)
      case Nil          => Expr(-1)
    }
  }

  /** Fully-qualified type name, with type parameters which are not known at compile time (e.g. `A` in `Box[A]`) named
    * at runtime, using their implicit `Schema` or `KindlingsSchema`.
    */
  @scala.annotation.nowarn("msg=is never used")
  protected def computeFullNameExpr[A: Type](derivedType: Option[??]): Expr[String] =
    Type[A].runtimePlainPrint { tpe =>
      import tpe.Underlying
      val objectName = typeMemberOfObjectName[tpe.Underlying]
      // Guard against self-summoning:
      // 1. SName for type A can never depend on Schema[A] (we're building it)
      // 2. Don't summon Schema for the top-level derived type (prevents circular dependency
      //    when `given Schema[X] = KindlingsSchema.derived[X]` summons itself)
      if (tpe.Underlying =:= Type[A]) objectName.map(Expr(_))
      else if (derivedType.exists(_.Underlying =:= tpe.Underlying)) objectName.map(Expr(_))
      else {
        implicit val SchemaUnderlying: Type[Schema[tpe.Underlying]] = TsTypes.TapirSchemaOf[tpe.Underlying]
        val fallback = Expr(objectName.getOrElse(Type.plainPrint[tpe.Underlying]))
        Type[Schema[tpe.Underlying]].summonExprIgnoring(ignoredImplicits*).toEither match {
          case Right(schemaExpr) =>
            Some(Expr.quote {
              Expr.splice(schemaExpr).name.map(_.show).getOrElse(Expr.splice(fallback))
            })
          case Left(_) =>
            implicit val KindlingsSchemaUnderlying: Type[KindlingsSchema[tpe.Underlying]] =
              TsTypes.KindlingsSchemaOf[tpe.Underlying]
            implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils
            Type[KindlingsSchema[tpe.Underlying]]
              .summonExprIgnoring(ignoredImplicits*)
              .toOption
              .map { ksExpr =>
                Expr.quote(TapirSchemaUtils.typeNameOf(Expr.splice(ksExpr), Expr.splice(fallback)))
              }
              .orElse(objectName.map(Expr(_)))
        }
      }
    }

  /** The name of the object declaring `B`, when `B` is an abstract or opaque type member of that object: the encoding
    * of Iron's `RefinedType`/`RefinedSubtype` (`object Key extends RefinedType[String, C]; type Key = Key.T`), of
    * neotype's (and monix-newtypes', zio-prelude's) `Newtype`/`Subtype` and of scala-newtype (`Name.Type`). Such a type
    * is named after its object (`pkg.Key`) rather than after the member (`pkg.Key.T`), whose short name (`T`, `Type`)
    * all of them share - otherwise two different maps would both be documented as `Map_T_T`.
    */
  protected def typeMemberOfObjectName[B: Type]: Option[String] =
    Type.pseudoCompanionObject[B].flatMap { companion =>
      val objectName = Type.plainPrint(using companion.Underlying).stripSuffix(".type")
      val name = Type.plainPrint[B]
      val member = if (name.startsWith(objectName + ".")) name.substring(objectName.length + 1) else ""
      if (member.nonEmpty && !member.exists(c => c == '.' || c == '[' || c == ' ')) Some(objectName) else None
    }

  // Annotation helpers

  private def collectAnnotationsExpr(annotations: List[UntypedExpr]): Expr[List[Any]] = {
    implicit val anyType: Type[Any] = TsTypes.AnyType
    // (a sealed trait carries an annotation for each of its subtypes on Scala 3, so this one can be long)
    listOf[Any](annotations.map(ann => ann.asTyped[Any]))
  }

  /** The annotations as the compiler returns them in declaration order: Hearth returns the compiler's own list, in
    * declaration order on Scala 2 and in reverse declaration order on Scala 3 (overridden there).
    */
  protected def annotationsInDeclarationOrder[X](annotations: List[X]): List[X] = annotations

  private val EncodedNameAnnotation = "sttp.tapir.Schema.annotations.encodedName"

  /** The class of an annotation (its type without type arguments), compared like tapir compares annotation classes. */
  private def annotationClass(ann: Expr_??): String = {
    val name = Type.plainPrint(using ann.Underlying)
    name.indexOf('[') match {
      case -1    => name
      case index => name.substring(0, index)
    }
  }

  private def isTapirAnnotation(ann: Expr_??): Boolean =
    annotationClass(ann).startsWith("sttp.tapir.Schema.annotations.")

  /** As tapir's (magnolia's) `mergeAnnotations`: the element's own annotations, then the inherited (tapir) ones of a
    * class the element does not have.
    */
  private def mergeInherited(own: List[Expr_??], inherited: List[Expr_??]): List[Expr_??] = {
    val ownClasses = own.map(annotationClass).toSet
    own ++ inherited.filter(ann => isTapirAnnotation(ann) && !ownClasses(annotationClass(ann)))
  }

  private val ignoredBaseTypes: Set[String] = Set(
    "scala.Any",
    "scala.AnyRef",
    "scala.AnyVal",
    "scala.Matchable",
    "java.lang.Object",
    "scala.Product",
    "scala.Equals",
    "scala.Serializable",
    "java.io.Serializable"
  )

  /** The base classes of `A` (linearized, without `A` itself and the universal ones), whose annotations its schema
    * inherits.
    */
  private def baseTypesOf[A: Type]: List[??] =
    Type[A].baseClasses.drop(1).filterNot(base => ignoredBaseTypes(Type.plainPrint(using base.Underlying)))

  private def ownTypeAnnotations[A: Type]: List[Expr_??] = {
    val source = annotationSourceOf[A]
    import source.Underlying as Source
    annotationsInDeclarationOrder(Type[Source].annotations)
  }

  /** A field's annotations: its own, then the ones of the members with the same name in the base classes (tapir's
    * inherited annotations, e.g. a `@description` on `def name: String` of a sealed trait).
    */
  private def fieldAnnotationsExpr[A: Type](fieldName: String, param: Parameter): Expr[List[Any]] = {
    val own = annotationsInDeclarationOrder(param.annotations)
    lazy val inherited = baseTypesOf[A].flatMap { base =>
      import base.Underlying as B
      Type[B].unsortedMethodsNamed(fieldName).filter(_.isDeclared).flatMap { method =>
        annotationsInDeclarationOrder(method.annotations)
      }
    }
    collectAnnotationsExpr(mergeInherited(own, inherited).map(_.asUntyped))
  }

  /** The annotations of a sum type (or enumeration) itself, in declaration order. */
  protected def typeAnnotationsExpr[A: Type]: Expr[List[Any]] =
    collectAnnotationsExpr(ownTypeAnnotations[A].map(_.asUntyped))

  /** The annotations of a product (case class, case object): its own, then the ones of its base classes (as tapir's
    * derivation, e.g. a `@description` on a sealed trait describes each subtype).
    */
  protected def productTypeAnnotationsExpr[A: Type]: Expr[List[Any]] = {
    val inherited = baseTypesOf[A].flatMap { base =>
      import base.Underlying as B
      annotationsInDeclarationOrder(Type[B].annotations)
    }
    collectAnnotationsExpr(mergeInherited(ownTypeAnnotations[A], inherited).map(_.asUntyped))
  }
}
