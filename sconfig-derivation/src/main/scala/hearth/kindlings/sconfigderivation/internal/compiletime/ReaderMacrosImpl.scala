package hearth.kindlings.sconfigderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.sconfigderivation.{
  ConfigDecodingError,
  ConfigKeyReader,
  ConfigReader,
  CoproductHint,
  ProductHint,
  SConfig
}
import hearth.kindlings.sconfigderivation.annotations.{configKey, transientField}
import hearth.kindlings.sconfigderivation.internal.runtime.SConfigDerivationUtils
import org.ekrich.config.{ConfigList, ConfigObject, ConfigValue}

@CrossMacroBundle
trait ReaderMacrosImpl
    extends SconfigDerivationTimeout
    with hearth.kindlings.derivation.compiletime.UserInstances
    with SconfigDerivationPolicy
    with hearth.kindlings.derivation.compiletime.MethodFolds
    with hearth.kindlings.derivation.compiletime.FlatFieldsConstruct
    with rules.ReaderUseCachedDefWhenAvailableRuleImpl
    with rules.ReaderUseImplicitWhenAvailableRuleImpl
    with rules.ReaderHandleAsBuiltInRuleImpl
    with rules.ReaderHandleAsValueTypeRuleImpl
    with rules.ReaderHandleAsOptionRuleImpl
    with rules.ReaderHandleAsMapRuleImpl
    with rules.ReaderHandleAsCollectionRuleImpl
    with rules.ReaderHandleAsNamedTupleRuleImpl
    with rules.ReaderHandleAsTupleRuleImpl
    with rules.ReaderHandleAsSingletonRuleImpl
    with rules.ReaderHandleAsCaseClassRuleImpl
    with rules.ReaderHandleAsEnumRuleImpl
    with rules.ReaderDerivationPolicyRuleImpl {
  this: MacroCommons & StdExtensions & AnnotationSupport & LoadStandardExtensionsOnce =>

  // $COVERAGE-OFF$
  override protected def derivationPolicyTypeClassName: String = "ConfigReader"
  // $COVERAGE-ON$

  // Entrypoints

  @scala.annotation.nowarn("msg=is never used")
  def deriveReaderTypeClass[A: Type](configExpr: Expr[SConfig]): Expr[ConfigReader[A]] = {
    implicit val ConfigReaderA: Type[ConfigReader[A]] = RTypes.ConfigReader[A]
    implicit val ConfigValueT: Type[ConfigValue] = RTypes.ConfigValue
    implicit val SConfigT: Type[SConfig] = RTypes.SConfig
    implicit val ErrorT: Type[ConfigDecodingError] = RTypes.ConfigDecodingError
    implicit val ResultA: Type[Either[ConfigDecodingError, A]] = RTypes.ReaderResult[A]
    val selfType: Option[??] = Some(Type[A].as_??)

    // semiEval: evaluate config at compile time for optimized codegen (pre-computed field names).
    // KNOWN ISSUE (hearth): semiEval fails on Inlined(...) wrapping module field access
    // like SConfig.default. Pending fix in hearth 0.3.1.
    val evConfig: Option[SConfig] = configExpr.semiEval.toOption

    deriveReaderFromCtxAndAdaptForEntrypoint[A, ConfigReader[A]](
      "ConfigReader.derived",
      selfType,
      evConfig,
      Some(configExpr)
    ) { callReader =>
      ValDefs.createVal[SConfig](configExpr).use { configVal =>
        Expr.quote {
          val cfg = Expr.splice(configVal)
          hearth.kindlings.sconfigderivation.internal.runtime.SconfigDerivationFactories.readerInstance[A] {
            (value: ConfigValue) =>
              val _ = value
              Expr.splice(callReader(Expr.quote(value), Expr.quote(cfg)))
          }
        }
      }
    }
  }

  /** Derives the reader body once, as a `def` at the instance scope (with the cached instances and helpers around the
    * whole instance), and lets `adapt` build the instance calling it.
    */
  def deriveReaderFromCtxAndAdaptForEntrypoint[A: Type, Out: Type](
      macroName: String,
      selfType: Option[??],
      evConfig: Option[SConfig],
      rootConfig: Option[Expr[SConfig]] = None
  )(
      adapt: ((Expr[ConfigValue], Expr[SConfig]) => Expr[Either[ConfigDecodingError, A]]) => Expr[Out]
  ): Expr[Out] = {
    implicit val ConfigValueT: Type[ConfigValue] = RTypes.ConfigValue
    implicit val SConfigT: Type[SConfig] = RTypes.SConfig
    implicit val ResultA: Type[Either[ConfigDecodingError, A]] = RTypes.ReaderResult[A]
    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          s"Provide an explicit type parameter, e.g.: $macroName[MyType](...)"
      )
    Log
      .namedScope(s"Deriving reader for ${Type[A].prettyPrint} at: ${Environment.currentPosition.prettyPrint}") {
        val cache = ValDefsCache.mlocal
        val entryKey = "entry-reader"
        val entryBuilder = ValDefBuilder.ofDef2[ConfigValue, SConfig, Either[ConfigDecodingError, A]](
          s"read_${Type[A].shortName}_instance"
        )
        for {
          _ <- ensureStandardExtensionsLoaded()
          _ <- MIO.scope {
            runSafe(cache.buildCachedWith(entryKey, entryBuilder) { case (_, (value, config)) =>
              runSafe(
                deriveReaderRecursively[A](using
                  ReaderCtx(Type[A], value, config, cache, selfType, evConfig, rootConfig)
                )
              )
            })
          }
          call <- cache.get2Ary[ConfigValue, SConfig, Either[ConfigDecodingError, A]](entryKey)
          cacheState <- cache.get
        } yield cacheState.toValDefs.use(_ => adapt(call.get))
      }
      .flatTap { result =>
        Log.info(s"Derived final reader result: ${result.prettyPrint}")
      }
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogReaderDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogReaderDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.sconfigderivation.debug.logDerivationForConfigReader or scalac option -Xmacro-settings:sconfigDerivation.logDerivation=true"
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

  def shouldWeLogReaderDerivation: Boolean = {
    implicit val LogDerivationT: Type[ConfigReader.LogDerivation] = RTypes.ReaderLogDerivation
    def logDerivationImported = Expr.summonImplicit[ConfigReader.LogDerivation].isDefined
    def logDerivationSetGlobally = (for {
      data <- Environment.typedSettings.toOption
      sub <- data.get("sconfigDerivation")
      shouldLog <- sub.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
    logDerivationImported || logDerivationSetGlobally
  }

  // Context

  final case class ReaderCtx[A](
      tpe: Type[A],
      value: Expr[ConfigValue],
      config: Expr[SConfig],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??],
      evaluatedConfig: Option[SConfig] = None,
      // The config expression of the entry point (`config` is a parameter of the cached defs): what per-instance
      // `lazy val`s of the reader (computed once, not per read) can read when the config is only known at runtime.
      rootConfig: Option[Expr[SConfig]] = None
  ) {

    /** The config for per-instance values: the entry point's config expression ([[config]] when it is not known). */
    def instanceConfig: Expr[SConfig] = rootConfig.getOrElse(config)

    def nest[B: Type](newValue: Expr[ConfigValue]): ReaderCtx[B] = copy[B](
      tpe = Type[B],
      value = newValue
    )

    def nestInCache(
        newValue: Expr[ConfigValue],
        newConfig: Expr[SConfig]
    ): ReaderCtx[A] = copy(
      value = newValue,
      config = newConfig
    )

    def getInstance[B: Type]: MIO[Option[Expr[ConfigReader[B]]]] = {
      implicit val ReaderB: Type[ConfigReader[B]] = RTypes.ConfigReader[B]
      cache.get0Ary[ConfigReader[B]]("cached-reader-instance")
    }

    def setInstance[B: Type](instance: Expr[ConfigReader[B]]): MIO[Unit] = {
      implicit val ReaderB: Type[ConfigReader[B]] = RTypes.ConfigReader[B]
      Log.info(s"Caching ConfigReader instance for ${Type[B].prettyPrint}") >>
        cache.buildCachedWith(
          "cached-reader-instance",
          ValDefBuilder.ofLazy[ConfigReader[B]](s"reader_${Type[B].shortName}")
        )(_ => instance)
    }

    /** A summoned instance as a lazy val of the derived instance: resolved once, not on every read. */
    def cachedInstance[B: Type](instance: Expr[ConfigReader[B]]): MIO[Expr[ConfigReader[B]]] =
      getInstance[B].flatMap {
        case Some(cached) => MIO.pure(cached)
        case None         => setInstance[B](instance) >> getInstance[B].map(_.get)
      }

    def getHelper[B: Type]: MIO[Option[(Expr[ConfigValue], Expr[SConfig]) => Expr[Either[ConfigDecodingError, B]]]] = {
      implicit val ResultB: Type[Either[ConfigDecodingError, B]] = RTypes.ReaderResult[B]
      implicit val ConfigValueT: Type[ConfigValue] = RTypes.ConfigValue
      implicit val SConfigT: Type[SConfig] = RTypes.SConfig
      cache.get2Ary[ConfigValue, SConfig, Either[ConfigDecodingError, B]]("cached-read-method")
    }

    def setHelper[B: Type](
        helper: (Expr[ConfigValue], Expr[SConfig]) => MIO[Expr[Either[ConfigDecodingError, B]]]
    ): MIO[Unit] = {
      implicit val ResultB: Type[Either[ConfigDecodingError, B]] = RTypes.ReaderResult[B]
      implicit val ConfigValueT: Type[ConfigValue] = RTypes.ConfigValue
      implicit val SConfigT: Type[SConfig] = RTypes.SConfig
      val defBuilder = ValDefBuilder
        .ofDef2[ConfigValue, SConfig, Either[ConfigDecodingError, B]](s"read_${Type[B].shortName}")
      for {
        _ <- Log.info(s"Forward-declaring read helper for ${Type[B].prettyPrint}")
        _ <- cache.forwardDeclare("cached-read-method", defBuilder)
        _ <- MIO.scope {
          runSafe(cache.buildCachedWith("cached-read-method", defBuilder) { case (_, (v, config)) =>
            runSafe(helper(v, config))
          })
        }
        _ <- Log.info(s"Defined read helper for ${Type[B].prettyPrint}")
      } yield ()
    }

    override def toString: String =
      s"read[${tpe.prettyPrint}](value = ${value.prettyPrint}, config = ${config.prettyPrint})"
  }
  object ReaderCtx {
    def from[A: Type](
        value: Expr[ConfigValue],
        config: Expr[SConfig],
        derivedType: Option[??],
        evaluatedConfig: Option[SConfig] = None
    ): ReaderCtx[A] = ReaderCtx(
      tpe = Type[A],
      value = value,
      config = config,
      cache = ValDefsCache.mlocal,
      derivedType = derivedType,
      evaluatedConfig = evaluatedConfig
    )
  }

  def rctx[A](implicit A: ReaderCtx[A]): ReaderCtx[A] = A

  implicit def currentReaderValueType[A: ReaderCtx]: Type[A] = rctx.tpe

  abstract class ReaderDerivationRule(val name: String) extends Rule {
    def apply[A: ReaderCtx]: MIO[Rule.Applicability[Expr[Either[ConfigDecodingError, A]]]]
  }

  // The actual derivation logic

  def deriveReaderRecursively[A: ReaderCtx]: MIO[Expr[Either[ConfigDecodingError, A]]] =
    Log
      .namedScope(s"Deriving reader for type ${Type[A].prettyPrint}") {
        rctx.getHelper[A].flatMap {
          case Some(helperCall) =>
            Log.info(s"Using cached reader helper for ${Type[A].prettyPrint}") >>
              MIO.pure(helperCall(rctx.value, rctx.config))
          case None =>
            rctx.setHelper[A] { (value, config) =>
              deriveReaderViaRules[A](using rctx.nestInCache(value, config))
            } >> rctx.getHelper[A].flatMap {
              case Some(helperCall) =>
                MIO.pure(helperCall(rctx.value, rctx.config))
              case None =>
                deriveReaderViaRules[A]
            }
        }
      }

  private def deriveReaderViaRules[A: ReaderCtx]: MIO[Expr[Either[ConfigDecodingError, A]]] =
    Log
      .namedScope(s"Deriving reader via rules for type ${Type[A].prettyPrint}") {
        Rules(
          ReaderUseImplicitWhenAvailableRule,
          ReaderDerivationPolicyRule,
          ReaderHandleAsBuiltInRule,
          ReaderHandleAsValueTypeRule,
          ReaderHandleAsOptionRule,
          // ReaderHandleAsMapRule is merged into ReaderHandleAsCollectionRule: a map is an `IsCollection` whose
          // proof is an `IsMapOf`, so we parse `IsCollection` once and dispatch via `.asMap`.
          ReaderHandleAsCollectionRule,
          ReaderHandleAsNamedTupleRule,
          ReaderHandleAsTupleRule,
          ReaderHandleAsSingletonRule,
          ReaderHandleAsCaseClassRule,
          ReaderHandleAsEnumRule
        )(_[A]).flatMap {
          case Right(result) =>
            Log.info(s"Derived reader for ${Type[A].prettyPrint}: ${result.prettyPrint}") >>
              MIO.pure(result)
          case Left(reasons) =>
            val reasonsStrings = reasons.toListMap.view.map { case (rule, reasons) =>
              if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
              else
                s" - The rule ${rule.name} was not applicable, for the following reasons: ${reasons.mkString(", ")}"
            }.toList
            val err = ReaderDerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
            Log.error(err.message) >> MIO.fail(err)
        }
      }

  // Types

  private[compiletime] object RTypes {

    def ConfigReader: Type.Ctor1[ConfigReader] = Type.Ctor1.of[ConfigReader]
    def ConfigKeyReader: Type.Ctor1[ConfigKeyReader] = Type.Ctor1.of[ConfigKeyReader]
    val ReaderLogDerivation: Type[hearth.kindlings.sconfigderivation.ConfigReader.LogDerivation] =
      Type.of[hearth.kindlings.sconfigderivation.ConfigReader.LogDerivation]
    val ConfigValue: Type.Lazy[ConfigValue] = Type.Lazy(Type.of[ConfigValue])
    val ConfigObject: Type.Lazy[ConfigObject] = Type.Lazy(Type.of[ConfigObject])
    val ConfigList: Type.Lazy[ConfigList] = Type.Lazy(Type.of[ConfigList])
    val ConfigDecodingError: Type.Lazy[ConfigDecodingError] = Type.Lazy(Type.of[ConfigDecodingError])
    val SConfig: Type.Lazy[SConfig] = Type.Lazy(Type.of[SConfig])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val Boolean: Type.Lazy[Boolean] = Type.Lazy(Type.of[Boolean])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val Long: Type.Lazy[Long] = Type.Lazy(Type.of[Long])
    val Double: Type.Lazy[Double] = Type.Lazy(Type.of[Double])
    val Float: Type.Lazy[Float] = Type.Lazy(Type.of[Float])
    val Short: Type.Lazy[Short] = Type.Lazy(Type.of[Short])
    val Byte: Type.Lazy[Byte] = Type.Lazy(Type.of[Byte])
    val Char: Type.Lazy[Char] = Type.Lazy(Type.of[Char])
    val BigDecimal: Type.Lazy[BigDecimal] = Type.Lazy(Type.of[BigDecimal])
    val BigInt: Type.Lazy[BigInt] = Type.Lazy(Type.of[BigInt])
    val Any: Type.Lazy[Any] = Type.Lazy(Type.of[Any])
    val ArrayAny: Type.Lazy[Array[Any]] = Type.Lazy(Type.of[Array[Any]])
    val EitherErrorAny: Type.Lazy[Either[ConfigDecodingError, Any]] =
      Type.Lazy(Type.of[Either[ConfigDecodingError, Any]])
    val ListEitherErrorAny: Type[List[Either[ConfigDecodingError, Any]]] =
      Type.of[List[Either[ConfigDecodingError, Any]]]
    val ListString: Type.Lazy[List[String]] = Type.Lazy(Type.of[List[String]])
    val ArrayString: Type.Lazy[Array[String]] = Type.Lazy(Type.of[Array[String]])
    val SetString: Type.Lazy[Set[String]] = Type.Lazy(Type.of[Set[String]])
    val OptionString: Type.Lazy[Option[String]] = Type.Lazy(Type.of[Option[String]])
    val StringToString: Type.Lazy[String => String] = Type.Lazy(Type.of[String => String])
    val ConfigKey: Type.Lazy[configKey] = Type.Lazy(Type.of[configKey])
    val TransientField: Type.Lazy[transientField] = Type.Lazy(Type.of[transientField])

    def ReaderResult[A: Type]: Type[Either[ConfigDecodingError, A]] =
      Type.of[Either[ConfigDecodingError, A]]

    def eitherStringType[A: Type]: Type[Either[String, A]] = Type.of[Either[String, A]]

    def optionType[A: Type]: Type[Option[A]] = Type.of[Option[A]]

    def productHintType[A: Type]: Type[ProductHint[A]] =
      Type.of[ProductHint[A]]

    def fieldCoproductHintType[A: Type]: Type[CoproductHint.Field[A]] =
      Type.of[CoproductHint.Field[A]]

    def firstSuccessCoproductHintType[A: Type]: Type[CoproductHint.FirstSuccess[A]] =
      Type.of[CoproductHint.FirstSuccess[A]]

    def wrappedCoproductHintType[A: Type]: Type[CoproductHint.Wrapped[A]] =
      Type.of[CoproductHint.Wrapped[A]]
  }
}
