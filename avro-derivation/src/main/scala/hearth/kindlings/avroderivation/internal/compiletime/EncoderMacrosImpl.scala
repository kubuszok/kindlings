package hearth.kindlings.avroderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.avroderivation.{AvroConfig, AvroEncoder, DecimalConfig}
import hearth.kindlings.avroderivation.annotations.{avroFixed, fieldName, transientField}
import org.apache.avro.Schema

@CrossMacroBundle
trait EncoderMacrosImpl
    extends AvroDerivationTimeout
    with hearth.kindlings.derivation.compiletime.UserInstances
    with AvroDerivationPolicy
    with rules.AvroEncoderUseCachedDefWhenAvailableRuleImpl
    with rules.AvroEncoderUseImplicitWhenAvailableRuleImpl
    with rules.AvroEncoderHandleAsLiteralTypeRuleImpl
    with rules.AvroEncoderUseBuiltInSupportRuleImpl
    with rules.AvroEncoderHandleAsValueTypeRuleImpl
    with rules.AvroEncoderHandleAsOptionRuleImpl
    with rules.AvroEncoderHandleAsEitherRuleImpl
    with rules.AvroEncoderHandleAsMapRuleImpl
    with rules.AvroEncoderHandleAsCollectionRuleImpl
    with rules.AvroEncoderHandleAsNamedTupleRuleImpl
    with rules.AvroEncoderHandleAsSingletonRuleImpl
    with rules.AvroEncoderHandleAsCaseClassRuleImpl
    with rules.AvroEncoderHandleAsEnumRuleImpl
    with rules.AvroEncoderDerivationPolicyRuleImpl {
  this: MacroCommons & StdExtensions & SchemaForMacrosImpl & AnnotationSupport & LoadStandardExtensionsOnce &
    NotNestedInAvroDerivation =>

  // $COVERAGE-OFF$
  override protected def derivationPolicyTypeClassName: String = "AvroEncoder"
  // $COVERAGE-ON$

  // Entrypoints

  def deriveEncoderEntryPoint[A: Type](configExpr: Expr[AvroConfig]): Expr[AvroEncoder[A]] = {
    abortWhenNestedInAvroDerivation("AvroEncoder.derived")
    deriveEncoderTypeClass[A](configExpr)
  }

  def deriveInlineEncodeEntryPoint[A: Type](valueExpr: Expr[A])(configExpr: Expr[AvroConfig]): Expr[Any] =
    deriveInlineEncode[A](valueExpr, configExpr)

  def deriveInlineEncode[A: Type](valueExpr: Expr[A], configExpr: Expr[AvroConfig]): Expr[Any] = {
    implicit val AnyT: Type[Any] = EncTypes.Any
    implicit val ConfigT: Type[AvroConfig] = EncTypes.AvroConfig
    // Evaluate the config at compile time when possible, so field-name mapping is a compile-time constant
    // (no per-field `config.transformFieldNames(name)` call). Falls back to the runtime call when not evaluable.
    val evConfig: Option[AvroConfig] = configExpr.semiEval.toOption

    deriveEncoderFromCtxAndAdaptForEntrypoint[A, Any]("AvroEncoder.encode") { fromCtx =>
      ValDefs.createVal[A](valueExpr).use { valueVal =>
        ValDefs.createVal[AvroConfig](configExpr).use { configVal =>
          Expr.quote {
            val _ = Expr.splice(valueVal)
            val _ = Expr.splice(configVal)
            Expr.splice(
              fromCtx(
                EncoderCtx.from(
                  valueVal,
                  configVal,
                  derivedType = None,
                  outerConfig = Some(configVal),
                  evaluatedConfig = evConfig,
                  instanceRoot = Some(Type[A].as_??)
                )
              )
            )
          }
        }
      }
    }
  }

  @scala.annotation.nowarn("msg=is never used")
  def deriveEncoderTypeClass[A: Type](configExpr: Expr[AvroConfig]): Expr[AvroEncoder[A]] = {
    implicit val AvroEncoderA: Type[AvroEncoder[A]] = EncTypes.AvroEncoder[A]
    implicit val AnyT: Type[Any] = EncTypes.Any
    implicit val SchemaT: Type[Schema] = EncTypes.Schema
    implicit val ConfigT: Type[AvroConfig] = EncTypes.AvroConfig
    val selfType: Option[??] = Some(Type[A].as_??)
    val evConfig: Option[AvroConfig] = configExpr.semiEval.toOption

    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"AvroEncoder.derived: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          "Provide an explicit type parameter, e.g.: AvroEncoder.derived[MyType]\n" +
          "or add a type ascription to the result variable."
      )

    Log
      .namedScope(
        s"Deriving encoder for ${Type[A].prettyPrint} at: ${Environment.currentPosition.prettyPrint}"
      ) {
        MIO.scope {
          val cache = ValDefsCache.mlocal

          // The record schema is derived once and cached in the instance's scope, where the encode body's case-class
          // rule finds it (`cached-encode-schema-for-A`) instead of deriving a second copy.
          val schemaExpr: Expr[Schema] = runSafe {
            for {
              // In the instance's cache: nested record schemas are shared with the schemas of the nested encoders.
              schema <- deriveSchemaInInstanceScope[A](configExpr, evConfig, cache, instanceRoot = selfType)
              cachedSchemaCtx = EncoderCtx[A](
                tpe = Type[A],
                value = Expr.quote(null.asInstanceOf[A]),
                config = configExpr,
                cache = cache,
                derivedType = selfType,
                evaluatedConfig = evConfig,
                instanceRoot = selfType
              )
              _ <- cachedSchemaCtx.setCachedSchemaForEncode[A](schema)
              cached <- cachedSchemaCtx.getCachedSchemaForEncode[A]
            } yield cached.get
          }

          val outerConfigExpr: Expr[AvroConfig] = runSafe {
            for {
              _ <- cache.buildCachedWith(
                "outer-config",
                ValDefBuilder.ofLazy[AvroConfig]("outerCfg")
              )(_ => configExpr)
              cfgOpt <- cache.get0Ary[AvroConfig]("outer-config")
            } yield cfgOpt.get
          }

          val defBuilder =
            ValDefBuilder.ofDef2[A, AvroConfig, Any](s"encode_${Type[A].shortName}")

          val encodeFn: ((Expr[A], Expr[AvroConfig]) => Expr[Any]) = runSafe {
            for {
              _ <- ensureStandardExtensionsLoaded()
              _ <- cache.forwardDeclare("codec-encode-body", defBuilder)
              _ <- MIO.scope {
                runSafe(cache.buildCachedWith("codec-encode-body", defBuilder) { case (_, (v, c)) =>
                  runSafe(
                    deriveEncoderRecursively[A](using
                      EncoderCtx(
                        tpe = Type[A],
                        value = v,
                        config = c,
                        cache = cache,
                        derivedType = selfType,
                        outerConfig = Some(outerConfigExpr),
                        evaluatedConfig = evConfig,
                        instanceRoot = selfType
                      )
                    )
                  )
                })
              }
              fn <- cache.get2Ary[A, AvroConfig, Any]("codec-encode-body")
            } yield fn.get
          }

          val vals = runSafe(cache.get)

          val resultExpr = Expr.quote {
            val sch = Expr.splice(schemaExpr)
            (hearth.kindlings.avroderivation.internal.runtime.AvroDerivationFactories
              .encoderInstanceWithSchema[A](
                sch,
                (value: A, cachedSchema: Schema) => {
                  val _ = value
                  val _ = cachedSchema
                  Expr.splice(encodeFn(Expr.quote(value), outerConfigExpr))
                }
              )): AvroEncoder[A]
          }
          vals.toValDefs.use(_ => resultExpr)
        }
      }
      .flatTap { result =>
        Log.info(s"Derived final encoder result: ${result.prettyPrint}")
      }
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        "AvroEncoder.derived",
        infoRendering = if (shouldWeLogEncoderDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogEncoderDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.avroderivation.debug.logDerivationForAvroEncoder or scalac option -Xmacro-settings:avroDerivation.logDerivation=true"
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

  // Handles logging, error reporting and prepending "cached" defs and vals to the result.

  def deriveEncoderFromCtxAndAdaptForEntrypoint[A: Type, Out: Type](macroName: String)(
      provideCtxAndAdapt: (EncoderCtx[A] => Expr[Any]) => Expr[Out]
  ): Expr[Out] = {
    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          s"Provide an explicit type parameter, e.g.: $macroName[MyType](...)\n" +
          "or add a type ascription to the result variable."
      )
    Log
      .namedScope(
        s"Deriving encoder for ${Type[A].prettyPrint} at: ${Environment.currentPosition.prettyPrint}"
      ) {
        MIO.scope {
          val fromCtx: (EncoderCtx[A] => Expr[Any]) = (ctx: EncoderCtx[A]) =>
            runSafe {
              for {
                _ <- ensureStandardExtensionsLoaded()
                result <- deriveEncoderRecursively[A](using ctx)
                cache <- ctx.cache.get
              } yield cache.toValDefs.use(_ => result)
            }

          provideCtxAndAdapt(fromCtx)
        }
      }
      .flatTap { result =>
        Log.info(s"Derived final encoder result: ${result.prettyPrint}")
      }
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogEncoderDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogEncoderDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.avroderivation.debug.logDerivationForAvroEncoder or scalac option -Xmacro-settings:avroDerivation.logDerivation=true"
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

  def shouldWeLogEncoderDerivation: Boolean = {
    implicit val LogDerivation: Type[AvroEncoder.LogDerivation] = EncTypes.EncoderLogDerivation
    def logDerivationImported = Expr.summonImplicit[AvroEncoder.LogDerivation].isDefined

    def logDerivationSetGlobally = (for {
      data <- Environment.typedSettings.toOption
      avroDerivation <- data.get("avroDerivation")
      shouldLog <- avroDerivation.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)

    logDerivationImported || logDerivationSetGlobally
  }

  /** The self-contained schema of `A` as a lazy val of the encoder instance (or the precomputed schema): built once,
    * not on every encoded value. Only when the schema can be built from the instance's config (`outerConfig`);
    * otherwise (an entry point without one) it is derived where it is used, as before.
    */
  protected def cachedEncodeSchema[A: Type](implicit ctx: EncoderCtx[A]): MIO[Expr[org.apache.avro.Schema]] =
    ctx.precomputedSchema match {
      case Some(schemaExpr) =>
        Log.info(s"Using precomputed schema for ${Type[A].prettyPrint}") >> MIO.pure(schemaExpr)
      case None if ctx.outerConfig.isEmpty =>
        deriveSelfContainedSchema[A](ctx.config, ctx.evaluatedConfig, ctx.instanceRoot)
      case None =>
        ctx.getCachedSchemaForEncode[A].flatMap {
          case Some(cached) =>
            Log.info(s"Using encoder-cached schema for ${Type[A].prettyPrint}") >> MIO.pure(cached)
          case None =>
            for {
              schema <- deriveSchemaInInstanceScope[A](
                ctx.schemaConfig,
                ctx.evaluatedConfig,
                ctx.cache,
                ctx.instanceRoot
              )
              _ <- ctx.setCachedSchemaForEncode[A](schema)
              result <- ctx.getCachedSchemaForEncode[A]
            } yield result.get
        }
    }

  // Context

  final case class EncoderCtx[A](
      tpe: Type[A],
      value: Expr[A],
      config: Expr[AvroConfig],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??],
      precomputedSchema: Option[Expr[org.apache.avro.Schema]] = None,
      outerConfig: Option[Expr[AvroConfig]] = None,
      evaluatedConfig: Option[AvroConfig] = None,
      // the type the instance is derived for, kept by `nest` (see `SchemaForCtx.instanceRoot`)
      instanceRoot: Option[??] = None
  ) {

    def schemaConfig: Expr[AvroConfig] = outerConfig.getOrElse(config)

    def nest[B: Type](newValue: Expr[B]): EncoderCtx[B] = copy[B](
      tpe = Type[B],
      value = newValue,
      precomputedSchema = None
    )

    def nestInCache(
        newValue: Expr[A],
        newConfig: Expr[AvroConfig]
    ): EncoderCtx[A] = copy(
      value = newValue,
      config = newConfig
    )

    def getCachedSchemaForEncode[B: Type]: MIO[Option[Expr[org.apache.avro.Schema]]] = {
      implicit val SchemaT: Type[org.apache.avro.Schema] = EncTypes.Schema
      cache.get0Ary[org.apache.avro.Schema](s"cached-encode-schema-for-${Type[B].plainPrint}")
    }
    def setCachedSchemaForEncode[B: Type](schemaExpr: Expr[org.apache.avro.Schema]): MIO[Unit] = {
      implicit val SchemaT: Type[org.apache.avro.Schema] = EncTypes.Schema
      Log.info(s"Caching encode schema for ${Type[B].prettyPrint}") >>
        cache.buildCachedWith(
          s"cached-encode-schema-for-${Type[B].plainPrint}",
          ValDefBuilder.ofLazy[org.apache.avro.Schema](s"encodeSchema_${Type[B].shortName}")
        )(_ => schemaExpr)
    }

    def getInstance[B: Type]: MIO[Option[Expr[AvroEncoder[B]]]] = {
      implicit val EncoderB: Type[AvroEncoder[B]] = EncTypes.AvroEncoder[B]
      cache.get0Ary[AvroEncoder[B]](s"cached-encoder-instance-${Type[B].plainPrint}")
    }
    def setInstance[B: Type](instance: Expr[AvroEncoder[B]]): MIO[Unit] = {
      implicit val EncoderB: Type[AvroEncoder[B]] = EncTypes.AvroEncoder[B]
      Log.info(s"Caching AvroEncoder instance for ${Type[B].prettyPrint}") >>
        cache.buildCachedWith(
          s"cached-encoder-instance-${Type[B].plainPrint}",
          ValDefBuilder.ofLazy[AvroEncoder[B]](s"encoder_${Type[B].shortName}")
        )(_ => instance)
    }

    def getHelper[B: Type]: MIO[Option[(Expr[B], Expr[AvroConfig]) => Expr[Any]]] = {
      implicit val AnyT: Type[Any] = EncTypes.Any
      implicit val ConfigT: Type[AvroConfig] = EncTypes.AvroConfig
      cache.get2Ary[B, AvroConfig, Any](s"cached-encode-method-${Type[B].plainPrint}")
    }
    def setHelper[B: Type](
        helper: (Expr[B], Expr[AvroConfig]) => MIO[Expr[Any]]
    ): MIO[Unit] = {
      implicit val AnyT: Type[Any] = EncTypes.Any
      implicit val ConfigT: Type[AvroConfig] = EncTypes.AvroConfig
      val cacheKey = s"cached-encode-method-${Type[B].plainPrint}"
      val defBuilder =
        ValDefBuilder.ofDef2[B, AvroConfig, Any](s"encode_${Type[B].shortName}")
      for {
        _ <- Log.info(s"Forward-declaring encode helper for ${Type[B].prettyPrint}")
        _ <- cache.forwardDeclare(cacheKey, defBuilder)
        _ <- MIO.scope {
          runSafe(cache.buildCachedWith(cacheKey, defBuilder) { case (_, (value, config)) =>
            runSafe(helper(value, config))
          })
        }
        _ <- Log.info(s"Defined encode helper for ${Type[B].prettyPrint}")
      } yield ()
    }

    override def toString: String =
      s"encode[${tpe.prettyPrint}](value = ${value.prettyPrint}, config = ${config.prettyPrint})"
  }
  object EncoderCtx {

    def from[A: Type](
        value: Expr[A],
        config: Expr[AvroConfig],
        derivedType: Option[??],
        precomputedSchema: Option[Expr[org.apache.avro.Schema]] = None,
        outerConfig: Option[Expr[AvroConfig]] = None,
        evaluatedConfig: Option[AvroConfig] = None,
        instanceRoot: Option[??] = None
    ): EncoderCtx[A] = EncoderCtx(
      tpe = Type[A],
      value = value,
      config = config,
      cache = ValDefsCache.mlocal,
      derivedType = derivedType,
      precomputedSchema = precomputedSchema,
      outerConfig = outerConfig,
      evaluatedConfig = evaluatedConfig,
      instanceRoot = instanceRoot
    )
  }

  def ectx[A](implicit A: EncoderCtx[A]): EncoderCtx[A] = A

  implicit def currentEncoderValueType[A: EncoderCtx]: Type[A] = ectx.tpe

  abstract class EncoderDerivationRule(val name: String) extends Rule {
    def apply[A: EncoderCtx]: MIO[Rule.Applicability[Expr[Any]]]
  }

  // The actual derivation logic

  def deriveEncoderRecursively[A: EncoderCtx]: MIO[Expr[Any]] =
    ectx.getHelper[A].flatMap {
      case Some(helperCall) =>
        Log.info(s"Found cached encoder helper for ${Type[A].prettyPrint}") >>
          MIO.pure(helperCall(ectx.value, ectx.config))
      case None =>
        ectx.getInstance[A].flatMap {
          case Some(instance) =>
            Log.info(s"Found cached encoder instance for ${Type[A].prettyPrint}") >>
              MIO.pure(Expr.quote {
                Expr.splice(instance).encode(Expr.splice(ectx.value))
              })
          case None =>
            ectx.setHelper[A] { (value, config) =>
              deriveEncoderRecursivelyViaRules[A](using ectx.nestInCache(value, config))
            } >> ectx.getHelper[A].flatMap {
              case Some(helperCall) => MIO.pure(helperCall(ectx.value, ectx.config))
              case None             =>
                MIO.fail(new Exception(s"Failed to build encoder helper for ${Type[A].prettyPrint}"))
            }
        }
    }

  private def deriveEncoderRecursivelyViaRules[A: EncoderCtx]: MIO[Expr[Any]] =
    Log
      .namedScope(s"Deriving encoder for type ${Type[A].prettyPrint}") {
        Rules(
          AvroEncoderHandleAsLiteralTypeRule,
          AvroEncoderUseImplicitWhenAvailableRule,
          AvroEncoderDerivationPolicyRule,
          AvroEncoderUseBuiltInSupportRule,
          AvroEncoderHandleAsValueTypeRule,
          AvroEncoderHandleAsOptionRule,
          AvroEncoderHandleAsEitherRule,
          // Map handling is folded into the collection rule (single IsCollection parse, dispatched via `.asMap`).
          AvroEncoderHandleAsCollectionRule,
          AvroEncoderHandleAsNamedTupleRule,
          AvroEncoderHandleAsSingletonRule,
          AvroEncoderHandleAsCaseClassRule,
          AvroEncoderHandleAsEnumRule
        )(_[A]).flatMap {
          case Right(result) =>
            Log.info(s"Derived encoder for ${Type[A].prettyPrint}: ${result.prettyPrint}") >>
              MIO.pure(result)
          case Left(reasons) =>
            val reasonsStrings = reasons.toListMap
              // .removed(AvroEncoderUseCachedDefWhenAvailableRule)
              .view.map { case (rule, reasons) =>
                if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
                else
                  s" - The rule ${rule.name} was not applicable, for the following reasons: ${reasons.mkString(", ")}"
              }.toList
            val err = EncoderDerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
            Log.error(err.message) >> MIO.fail(err)
        }
      }

  // Types

  private[compiletime] object EncTypes {

    def AvroEncoder: Type.Ctor1[AvroEncoder] = Type.Ctor1.of[AvroEncoder]
    val EncoderLogDerivation: Type[hearth.kindlings.avroderivation.AvroEncoder.LogDerivation] =
      Type.of[hearth.kindlings.avroderivation.AvroEncoder.LogDerivation]
    val Schema: Type.Lazy[Schema] = Type.Lazy(Type.of[Schema])
    val AvroConfig: Type.Lazy[AvroConfig] = Type.Lazy(Type.of[AvroConfig])
    val DecimalConfig: Type.Lazy[DecimalConfig] = Type.Lazy(Type.of[DecimalConfig])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val Any: Type.Lazy[Any] = Type.Lazy(Type.of[Any])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val Product: Type.Lazy[Product] = Type.Lazy(Type.of[Product])
    val FieldName: Type.Lazy[fieldName] = Type.Lazy(Type.of[fieldName])
    val TransientField: Type.Lazy[transientField] = Type.Lazy(Type.of[transientField])
    val AvroFixed: Type.Lazy[avroFixed] = Type.Lazy(Type.of[avroFixed])
  }
}
