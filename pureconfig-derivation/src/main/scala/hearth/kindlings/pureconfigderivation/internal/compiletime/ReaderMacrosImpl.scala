package hearth.kindlings.pureconfigderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.pureconfigderivation.{
  KindlingsConfigKeyReader,
  KindlingsConfigReader,
  KindlingsCoproductHint,
  KindlingsProductHint,
  PureConfig
}
import hearth.kindlings.pureconfigderivation.annotations.{configKey, transientField}
import hearth.kindlings.pureconfigderivation.internal.runtime.PureConfigDerivationUtils
import pureconfig.ConfigReader
import pureconfig.ConfigCursor
import pureconfig.error.ConfigReaderFailures

@CrossMacroBundle
trait ReaderMacrosImpl
    extends PureconfigDerivationTimeout
    with hearth.kindlings.derivation.compiletime.UserInstances
    with PureconfigDerivationPolicy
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
  override protected def derivationPolicyTypeClassName: String = "KindlingsConfigReader"
  // $COVERAGE-ON$

  // Entrypoints

  @scala.annotation.nowarn("msg=is never used")
  def deriveReaderTypeClass[A: Type](configExpr: Expr[PureConfig]): Expr[KindlingsConfigReader[A]] = {
    implicit val ConfigReaderA: Type[ConfigReader[A]] = RTypes.ConfigReader[A]
    implicit val KindlingsConfigReaderA: Type[KindlingsConfigReader[A]] = RTypes.KindlingsConfigReader[A]
    implicit val ConfigCursorT: Type[ConfigCursor] = RTypes.ConfigCursor
    implicit val PureConfigT: Type[PureConfig] = RTypes.PureConfig
    implicit val FailuresT: Type[ConfigReaderFailures] = RTypes.ConfigReaderFailures
    implicit val ResultA: Type[Either[ConfigReaderFailures, A]] = RTypes.ReaderResult[A]
    val selfType: Option[??] = Some(Type[A].as_??)

    // semiEval: evaluate config at compile time for optimized codegen (pre-computed field names).
    // KNOWN ISSUE (hearth): semiEval fails on Inlined(...) wrapping module field access
    // like PureConfig.default. Pending fix in hearth 0.3.1.
    val evConfig: Option[PureConfig] = configExpr.semiEval.toOption

    deriveReaderFromCtxAndAdaptForEntrypoint[A, KindlingsConfigReader[A]](
      "KindlingsConfigReader.derived",
      selfType,
      evConfig,
      Some(configExpr)
    ) { callReader =>
      ValDefs.createVal[PureConfig](configExpr).use { configVal =>
        Expr.quote {
          val cfg = Expr.splice(configVal)
          hearth.kindlings.pureconfigderivation.internal.runtime.PureconfigDerivationFactories.readerInstance[A] {
            (cur: ConfigCursor) =>
              val _ = cur
              Expr.splice(callReader(Expr.quote(cur), Expr.quote(cfg)))
          }
        }
      }
    }
  }

  // Handles logging, error reporting and prepending "cached" defs and vals to the result.

  /** Derives the reader body once, as a `def` at the instance scope (with the cached instances and helpers around the
    * whole instance), and lets `adapt` build the instance calling it.
    */
  def deriveReaderFromCtxAndAdaptForEntrypoint[A: Type, Out: Type](
      macroName: String,
      selfType: Option[??],
      evConfig: Option[PureConfig],
      rootConfig: Option[Expr[PureConfig]] = None
  )(
      adapt: ((Expr[ConfigCursor], Expr[PureConfig]) => Expr[Either[ConfigReaderFailures, A]]) => Expr[Out]
  ): Expr[Out] = {
    implicit val ConfigCursorT: Type[ConfigCursor] = RTypes.ConfigCursor
    implicit val PureConfigT: Type[PureConfig] = RTypes.PureConfig
    implicit val ResultA: Type[Either[ConfigReaderFailures, A]] = RTypes.ReaderResult[A]
    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          s"Provide an explicit type parameter, e.g.: $macroName[MyType](...)\n" +
          "or add a type ascription to the result variable."
      )
    Log
      .namedScope(
        s"Deriving reader for ${Type[A].prettyPrint} at: ${Environment.currentPosition.prettyPrint}"
      ) {
        val cache = ValDefsCache.mlocal
        val entryKey = "entry-reader"
        val entryBuilder = ValDefBuilder.ofDef2[ConfigCursor, PureConfig, Either[ConfigReaderFailures, A]](
          s"read_${Type[A].shortName}_instance"
        )
        for {
          _ <- ensureStandardExtensionsLoaded()
          _ <- MIO.scope {
            runSafe(cache.buildCachedWith(entryKey, entryBuilder) { case (_, (cursor, config)) =>
              runSafe(
                deriveReaderRecursively[A](using
                  ReaderCtx(Type[A], cursor, config, cache, selfType, evConfig, rootConfig)
                )
              )
            })
          }
          call <- cache.get2Ary[ConfigCursor, PureConfig, Either[ConfigReaderFailures, A]](entryKey)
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
          "Enable debug logging with: import hearth.kindlings.pureconfigderivation.debug.logDerivationForKindlingsConfigReader or scalac option -Xmacro-settings:pureconfigDerivation.logDerivation=true"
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
    implicit val LogDerivationT: Type[KindlingsConfigReader.LogDerivation] = RTypes.ReaderLogDerivation
    def logDerivationImported = Expr.summonImplicit[KindlingsConfigReader.LogDerivation].isDefined

    def logDerivationSetGlobally = (for {
      data <- Environment.typedSettings.toOption
      pcDerivation <- data.get("pureconfigDerivation")
      shouldLog <- pcDerivation.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)

    logDerivationImported || logDerivationSetGlobally
  }

  // Context

  final case class ReaderCtx[A](
      tpe: Type[A],
      cursor: Expr[ConfigCursor],
      config: Expr[PureConfig],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??],
      evaluatedConfig: Option[PureConfig] = None,
      // The config expression of the entry point (`config` is a parameter of the cached defs): what per-instance
      // `lazy val`s of the reader (computed once, not per read) can read when the config is only known at runtime.
      rootConfig: Option[Expr[PureConfig]] = None
  ) {

    /** The config for per-instance values: the entry point's config expression ([[config]] when it is not known). */
    def instanceConfig: Expr[PureConfig] = rootConfig.getOrElse(config)

    def nest[B: Type](newCursor: Expr[ConfigCursor]): ReaderCtx[B] = copy[B](
      tpe = Type[B],
      cursor = newCursor
    )

    def nestInCache(
        newCursor: Expr[ConfigCursor],
        newConfig: Expr[PureConfig]
    ): ReaderCtx[A] = copy(
      cursor = newCursor,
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

    def getHelper[B: Type]
        : MIO[Option[(Expr[ConfigCursor], Expr[PureConfig]) => Expr[Either[ConfigReaderFailures, B]]]] = {
      implicit val ResultB: Type[Either[ConfigReaderFailures, B]] = RTypes.ReaderResult[B]
      implicit val ConfigCursorT: Type[ConfigCursor] = RTypes.ConfigCursor
      implicit val PureConfigT: Type[PureConfig] = RTypes.PureConfig
      cache.get2Ary[ConfigCursor, PureConfig, Either[ConfigReaderFailures, B]]("cached-read-method")
    }
    def setHelper[B: Type](
        helper: (Expr[ConfigCursor], Expr[PureConfig]) => MIO[Expr[Either[ConfigReaderFailures, B]]]
    ): MIO[Unit] = {
      implicit val ResultB: Type[Either[ConfigReaderFailures, B]] = RTypes.ReaderResult[B]
      implicit val ConfigCursorT: Type[ConfigCursor] = RTypes.ConfigCursor
      implicit val PureConfigT: Type[PureConfig] = RTypes.PureConfig
      val defBuilder = ValDefBuilder
        .ofDef2[ConfigCursor, PureConfig, Either[ConfigReaderFailures, B]](s"read_${Type[B].shortName}")
      for {
        _ <- Log.info(s"Forward-declaring read helper for ${Type[B].prettyPrint}")
        _ <- cache.forwardDeclare("cached-read-method", defBuilder)
        _ <- MIO.scope {
          runSafe(cache.buildCachedWith("cached-read-method", defBuilder) { case (_, (cur, config)) =>
            runSafe(helper(cur, config))
          })
        }
        _ <- Log.info(s"Defined read helper for ${Type[B].prettyPrint}")
      } yield ()
    }

    override def toString: String =
      s"read[${tpe.prettyPrint}](cursor = ${cursor.prettyPrint}, config = ${config.prettyPrint})"
  }
  object ReaderCtx {

    def from[A: Type](
        cursor: Expr[ConfigCursor],
        config: Expr[PureConfig],
        derivedType: Option[??],
        evaluatedConfig: Option[PureConfig] = None,
        rootConfig: Option[Expr[PureConfig]] = None
    ): ReaderCtx[A] = ReaderCtx(
      tpe = Type[A],
      cursor = cursor,
      config = config,
      cache = ValDefsCache.mlocal,
      derivedType = derivedType,
      evaluatedConfig = evaluatedConfig,
      rootConfig = rootConfig
    )
  }

  def rctx[A](implicit A: ReaderCtx[A]): ReaderCtx[A] = A

  implicit def currentReaderValueType[A: ReaderCtx]: Type[A] = rctx.tpe

  abstract class ReaderDerivationRule(val name: String) extends Rule {
    def apply[A: ReaderCtx]: MIO[Rule.Applicability[Expr[Either[ConfigReaderFailures, A]]]]
  }

  // The actual derivation logic

  def deriveReaderRecursively[A: ReaderCtx]: MIO[Expr[Either[ConfigReaderFailures, A]]] =
    Log
      .namedScope(s"Deriving reader for type ${Type[A].prettyPrint}") {
        rctx.getHelper[A].flatMap {
          case Some(helperCall) =>
            Log.info(s"Using cached reader helper for ${Type[A].prettyPrint}") >>
              MIO.pure(helperCall(rctx.cursor, rctx.config))
          case None =>
            rctx.setHelper[A] { (cur, config) =>
              deriveReaderViaRules[A](using rctx.nestInCache(cur, config))
            } >> rctx.getHelper[A].flatMap {
              case Some(helperCall) =>
                MIO.pure(helperCall(rctx.cursor, rctx.config))
              case None =>
                deriveReaderViaRules[A]
            }
        }
      }

  private def deriveReaderViaRules[A: ReaderCtx]: MIO[Expr[Either[ConfigReaderFailures, A]]] =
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
    def KindlingsConfigReader: Type.Ctor1[KindlingsConfigReader] = Type.Ctor1.of[KindlingsConfigReader]
    def KindlingsConfigKeyReader: Type.Ctor1[KindlingsConfigKeyReader] = Type.Ctor1.of[KindlingsConfigKeyReader]
    val ReaderLogDerivation: Type[hearth.kindlings.pureconfigderivation.KindlingsConfigReader.LogDerivation] =
      Type.of[hearth.kindlings.pureconfigderivation.KindlingsConfigReader.LogDerivation]
    val ConfigCursor: Type.Lazy[ConfigCursor] = Type.Lazy(Type.of[ConfigCursor])
    val ConfigObjectCursor: Type.Lazy[pureconfig.ConfigObjectCursor] = Type.Lazy(Type.of[pureconfig.ConfigObjectCursor])
    val ConfigListCursor: Type.Lazy[pureconfig.ConfigListCursor] = Type.Lazy(Type.of[pureconfig.ConfigListCursor])
    val ConfigReaderFailures: Type.Lazy[ConfigReaderFailures] = Type.Lazy(Type.of[ConfigReaderFailures])
    val PureConfig: Type.Lazy[PureConfig] = Type.Lazy(Type.of[PureConfig])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val Long: Type.Lazy[Long] = Type.Lazy(Type.of[Long])
    val Double: Type.Lazy[Double] = Type.Lazy(Type.of[Double])
    val Boolean: Type.Lazy[Boolean] = Type.Lazy(Type.of[Boolean])
    val Float: Type.Lazy[Float] = Type.Lazy(Type.of[Float])
    val Short: Type.Lazy[Short] = Type.Lazy(Type.of[Short])
    val Byte: Type.Lazy[Byte] = Type.Lazy(Type.of[Byte])
    val Any: Type.Lazy[Any] = Type.Lazy(Type.of[Any])
    val ArrayAny: Type.Lazy[Array[Any]] = Type.Lazy(Type.of[Array[Any]])
    val EitherFailuresAny: Type.Lazy[Either[ConfigReaderFailures, Any]] =
      Type.Lazy(Type.of[Either[ConfigReaderFailures, Any]])
    val ListEitherFailuresAny: Type[List[Either[ConfigReaderFailures, Any]]] =
      Type.of[List[Either[ConfigReaderFailures, Any]]]
    val OptionFailures: Type[Option[ConfigReaderFailures]] = Type.of[Option[ConfigReaderFailures]]
    val ListString: Type.Lazy[List[String]] = Type.Lazy(Type.of[List[String]])
    val ArrayString: Type.Lazy[Array[String]] = Type.Lazy(Type.of[Array[String]])
    val SetString: Type.Lazy[Set[String]] = Type.Lazy(Type.of[Set[String]])
    val OptionString: Type.Lazy[Option[String]] = Type.Lazy(Type.of[Option[String]])
    val StringToString: Type.Lazy[String => String] = Type.Lazy(Type.of[String => String])
    val ConfigKey: Type.Lazy[configKey] = Type.Lazy(Type.of[configKey])
    val TransientField: Type.Lazy[transientField] = Type.Lazy(Type.of[transientField])

    def ReaderResult[A: Type]: Type[Either[ConfigReaderFailures, A]] =
      Type.of[Either[ConfigReaderFailures, A]]

    def eitherStringType[A: Type]: Type[Either[String, A]] = Type.of[Either[String, A]]

    def optionType[A: Type]: Type[Option[A]] = Type.of[Option[A]]

    def kindlingsProductHintType[A: Type]: Type[KindlingsProductHint[A]] =
      Type.of[KindlingsProductHint[A]]

    def fieldCoproductHintType[A: Type]: Type[KindlingsCoproductHint.Field[A]] =
      Type.of[KindlingsCoproductHint.Field[A]]

    def wrappedCoproductHintType[A: Type]: Type[KindlingsCoproductHint.Wrapped[A]] =
      Type.of[KindlingsCoproductHint.Wrapped[A]]

    def firstSuccessCoproductHintType[A: Type]: Type[KindlingsCoproductHint.FirstSuccess[A]] =
      Type.of[KindlingsCoproductHint.FirstSuccess[A]]
  }
}
