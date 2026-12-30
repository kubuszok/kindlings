package hearth.kindlings.pureconfigderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.std.*

import com.typesafe.config.ConfigValue
import hearth.kindlings.pureconfigderivation.{
  KindlingsConfigKeyWriter,
  KindlingsConfigWriter,
  KindlingsCoproductHint,
  KindlingsProductHint,
  PureConfig
}
import hearth.kindlings.pureconfigderivation.annotations.{configKey, transientField}
import pureconfig.ConfigWriter

@CrossMacroBundle
trait WriterMacrosImpl
    extends PureconfigDerivationTimeout
    with hearth.kindlings.derivation.compiletime.UserInstances
    with PureconfigDerivationPolicy
    with rules.WriterUseCachedDefWhenAvailableRuleImpl
    with rules.WriterUseImplicitWhenAvailableRuleImpl
    with rules.WriterHandleAsBuiltInRuleImpl
    with rules.WriterHandleAsValueTypeRuleImpl
    with rules.WriterHandleAsOptionRuleImpl
    with rules.WriterHandleAsMapRuleImpl
    with rules.WriterHandleAsCollectionRuleImpl
    with rules.WriterHandleAsNamedTupleRuleImpl
    with rules.WriterHandleAsTupleRuleImpl
    with rules.WriterHandleAsSingletonRuleImpl
    with rules.WriterHandleAsCaseClassRuleImpl
    with rules.WriterHandleAsEnumRuleImpl
    with rules.WriterDerivationPolicyRuleImpl {
  this: MacroCommons & StdExtensions & AnnotationSupport & LoadStandardExtensionsOnce =>

  // $COVERAGE-OFF$
  override protected def derivationPolicyTypeClassName: String = "KindlingsConfigWriter"
  // $COVERAGE-ON$

  // Entrypoints

  @scala.annotation.nowarn("msg=is never used")
  def deriveWriterTypeClass[A: Type](configExpr: Expr[PureConfig]): Expr[KindlingsConfigWriter[A]] = {
    implicit val WriterA: Type[ConfigWriter[A]] = WTypes.ConfigWriter[A]
    implicit val KindlingsWriterA: Type[KindlingsConfigWriter[A]] = WTypes.KindlingsConfigWriter[A]
    implicit val ConfigValueT: Type[ConfigValue] = WTypes.ConfigValue
    implicit val PureConfigT: Type[PureConfig] = WTypes.PureConfig
    val selfType: Option[??] = Some(Type[A].as_??)

    // semiEval: evaluate config at compile time for optimized codegen (pre-computed field names).
    // KNOWN ISSUE (hearth): semiEval fails on Inlined(...) wrapping module field access
    // like PureConfig.default. Pending fix in hearth 0.3.1.
    val evConfig: Option[PureConfig] = configExpr.semiEval.toOption

    deriveWriterFromCtxAndAdaptForEntrypoint[A, KindlingsConfigWriter[A]](
      "KindlingsConfigWriter.derived",
      selfType,
      evConfig,
      Some(configExpr)
    ) { callWriter =>
      ValDefs.createVal[PureConfig](configExpr).use { configVal =>
        Expr.quote {
          val cfg = Expr.splice(configVal)
          hearth.kindlings.pureconfigderivation.internal.runtime.PureconfigDerivationFactories.writerInstance[A] {
            (a: A) =>
              val _ = a
              Expr.splice(callWriter(Expr.quote(a), Expr.quote(cfg)))
          }
        }
      }
    }
  }

  // Handles logging, error reporting and prepending "cached" defs and vals to the result.

  /** Derives the writer body once, as a `def` at the instance scope (with the cached instances and helpers around the
    * whole instance), and lets `adapt` build the instance calling it.
    */
  def deriveWriterFromCtxAndAdaptForEntrypoint[A: Type, Out: Type](
      macroName: String,
      selfType: Option[??],
      evConfig: Option[PureConfig],
      rootConfig: Option[Expr[PureConfig]] = None
  )(
      adapt: ((Expr[A], Expr[PureConfig]) => Expr[ConfigValue]) => Expr[Out]
  ): Expr[Out] = {
    implicit val ConfigValueT: Type[ConfigValue] = WTypes.ConfigValue
    implicit val PureConfigT: Type[PureConfig] = WTypes.PureConfig
    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          s"Provide an explicit type parameter, e.g.: $macroName[MyType](...)\n" +
          "or add a type ascription to the result variable."
      )
    Log
      .namedScope(
        s"Deriving writer for ${Type[A].prettyPrint} at: ${Environment.currentPosition.prettyPrint}"
      ) {
        val cache = ValDefsCache.mlocal
        val entryKey = "entry-writer"
        val entryBuilder = ValDefBuilder.ofDef2[A, PureConfig, ConfigValue](s"write_${Type[A].shortName}_instance")
        for {
          _ <- ensureStandardExtensionsLoaded()
          _ <- MIO.scope {
            runSafe(cache.buildCachedWith(entryKey, entryBuilder) { case (_, (value, config)) =>
              runSafe(
                deriveWriterRecursively[A](using
                  WriterCtx(Type[A], value, config, cache, selfType, evConfig, rootConfig)
                )
              )
            })
          }
          call <- cache.get2Ary[A, PureConfig, ConfigValue](entryKey)
          cacheState <- cache.get
        } yield cacheState.toValDefs.use(_ => adapt(call.get))
      }
      .flatTap { result =>
        Log.info(s"Derived final writer result: ${result.prettyPrint}")
      }
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogWriterDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogWriterDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.pureconfigderivation.debug.logDerivationForKindlingsConfigWriter or scalac option -Xmacro-settings:pureconfigDerivation.logDerivation=true"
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

  def shouldWeLogWriterDerivation: Boolean = {
    implicit val LogDerivationT: Type[KindlingsConfigWriter.LogDerivation] = WTypes.WriterLogDerivation
    def logDerivationImported = Expr.summonImplicit[KindlingsConfigWriter.LogDerivation].isDefined

    def logDerivationSetGlobally = (for {
      data <- Environment.typedSettings.toOption
      pcDerivation <- data.get("pureconfigDerivation")
      shouldLog <- pcDerivation.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)

    logDerivationImported || logDerivationSetGlobally
  }

  // Context

  final case class WriterCtx[A](
      tpe: Type[A],
      value: Expr[A],
      config: Expr[PureConfig],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??],
      evaluatedConfig: Option[PureConfig] = None,
      // The config expression of the entry point (`config` is a parameter of the cached defs): what per-instance
      // `lazy val`s of the writer (computed once, not per write) can read when the config is only known at runtime.
      rootConfig: Option[Expr[PureConfig]] = None
  ) {

    /** The config for per-instance values: the entry point's config expression ([[config]] when it is not known). */
    def instanceConfig: Expr[PureConfig] = rootConfig.getOrElse(config)

    def nest[B: Type](newValue: Expr[B]): WriterCtx[B] = copy[B](
      tpe = Type[B],
      value = newValue
    )

    def nestInCache(
        newValue: Expr[A],
        newConfig: Expr[PureConfig]
    ): WriterCtx[A] = copy(
      value = newValue,
      config = newConfig
    )

    def getInstance[B: Type]: MIO[Option[Expr[ConfigWriter[B]]]] = {
      implicit val WriterB: Type[ConfigWriter[B]] = WTypes.ConfigWriter[B]
      cache.get0Ary[ConfigWriter[B]]("cached-writer-instance")
    }
    def setInstance[B: Type](instance: Expr[ConfigWriter[B]]): MIO[Unit] = {
      implicit val WriterB: Type[ConfigWriter[B]] = WTypes.ConfigWriter[B]
      Log.info(s"Caching ConfigWriter instance for ${Type[B].prettyPrint}") >>
        cache.buildCachedWith(
          "cached-writer-instance",
          ValDefBuilder.ofLazy[ConfigWriter[B]](s"writer_${Type[B].shortName}")
        )(_ => instance)
    }

    /** A summoned instance as a lazy val of the derived instance: resolved once, not on every write. */
    def cachedInstance[B: Type](instance: Expr[ConfigWriter[B]]): MIO[Expr[ConfigWriter[B]]] =
      getInstance[B].flatMap {
        case Some(cached) => MIO.pure(cached)
        case None         => setInstance[B](instance) >> getInstance[B].map(_.get)
      }

    def getHelper[B: Type]: MIO[Option[(Expr[B], Expr[PureConfig]) => Expr[ConfigValue]]] = {
      implicit val ConfigValueT: Type[ConfigValue] = WTypes.ConfigValue
      implicit val PureConfigT: Type[PureConfig] = WTypes.PureConfig
      cache.get2Ary[B, PureConfig, ConfigValue]("cached-write-method")
    }
    def setHelper[B: Type](
        helper: (Expr[B], Expr[PureConfig]) => MIO[Expr[ConfigValue]]
    ): MIO[Unit] = {
      implicit val ConfigValueT: Type[ConfigValue] = WTypes.ConfigValue
      implicit val PureConfigT: Type[PureConfig] = WTypes.PureConfig
      val defBuilder =
        ValDefBuilder.ofDef2[B, PureConfig, ConfigValue](s"write_${Type[B].shortName}")
      for {
        _ <- Log.info(s"Forward-declaring write helper for ${Type[B].prettyPrint}")
        _ <- cache.forwardDeclare("cached-write-method", defBuilder)
        _ <- MIO.scope {
          runSafe(cache.buildCachedWith("cached-write-method", defBuilder) { case (_, (value, config)) =>
            runSafe(helper(value, config))
          })
        }
        _ <- Log.info(s"Defined write helper for ${Type[B].prettyPrint}")
      } yield ()
    }

    override def toString: String =
      s"write[${tpe.prettyPrint}](value = ${value.prettyPrint}, config = ${config.prettyPrint})"
  }
  object WriterCtx {

    def from[A: Type](
        value: Expr[A],
        config: Expr[PureConfig],
        derivedType: Option[??],
        evaluatedConfig: Option[PureConfig] = None,
        rootConfig: Option[Expr[PureConfig]] = None
    ): WriterCtx[A] = WriterCtx(
      tpe = Type[A],
      value = value,
      config = config,
      cache = ValDefsCache.mlocal,
      derivedType = derivedType,
      evaluatedConfig = evaluatedConfig,
      rootConfig = rootConfig
    )
  }

  def wctx[A](implicit A: WriterCtx[A]): WriterCtx[A] = A

  implicit def currentWriterValueType[A: WriterCtx]: Type[A] = wctx.tpe

  abstract class WriterDerivationRule(val name: String) extends Rule {
    def apply[A: WriterCtx]: MIO[Rule.Applicability[Expr[ConfigValue]]]
  }

  // The actual derivation logic

  def deriveWriterRecursively[A: WriterCtx]: MIO[Expr[ConfigValue]] =
    Log
      .namedScope(s"Deriving writer for type ${Type[A].prettyPrint}") {
        wctx.getHelper[A].flatMap {
          case Some(helperCall) =>
            Log.info(s"Using cached writer helper for ${Type[A].prettyPrint}") >>
              MIO.pure(helperCall(wctx.value, wctx.config))
          case None =>
            wctx.setHelper[A] { (value, config) =>
              deriveWriterViaRules[A](using wctx.nestInCache(value, config))
            } >> wctx.getHelper[A].flatMap {
              case Some(helperCall) =>
                MIO.pure(helperCall(wctx.value, wctx.config))
              case None =>
                deriveWriterViaRules[A]
            }
        }
      }

  private def deriveWriterViaRules[A: WriterCtx]: MIO[Expr[ConfigValue]] =
    Log
      .namedScope(s"Deriving writer via rules for type ${Type[A].prettyPrint}") {
        Rules(
          WriterUseImplicitWhenAvailableRule,
          WriterDerivationPolicyRule,
          WriterHandleAsBuiltInRule,
          WriterHandleAsValueTypeRule,
          WriterHandleAsOptionRule,
          // WriterHandleAsMapRule is merged into WriterHandleAsCollectionRule: a map is an `IsCollection` whose
          // proof is an `IsMapOf`, so we parse `IsCollection` once and dispatch via `.asMap`.
          WriterHandleAsCollectionRule,
          WriterHandleAsNamedTupleRule,
          WriterHandleAsTupleRule,
          WriterHandleAsSingletonRule,
          WriterHandleAsCaseClassRule,
          WriterHandleAsEnumRule
        )(_[A]).flatMap {
          case Right(result) =>
            Log.info(s"Derived writer for ${Type[A].prettyPrint}: ${result.prettyPrint}") >>
              MIO.pure(result)
          case Left(reasons) =>
            val reasonsStrings = reasons.toListMap.view.map { case (rule, reasons) =>
              if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
              else
                s" - The rule ${rule.name} was not applicable, for the following reasons: ${reasons.mkString(", ")}"
            }.toList
            val err = WriterDerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
            Log.error(err.message) >> MIO.fail(err)
        }
      }

  // Types

  private[compiletime] object WTypes {

    def ConfigWriter: Type.Ctor1[ConfigWriter] = Type.Ctor1.of[ConfigWriter]
    def KindlingsConfigWriter: Type.Ctor1[KindlingsConfigWriter] = Type.Ctor1.of[KindlingsConfigWriter]
    def KindlingsConfigKeyWriter: Type.Ctor1[KindlingsConfigKeyWriter] = Type.Ctor1.of[KindlingsConfigKeyWriter]
    val WriterLogDerivation: Type[hearth.kindlings.pureconfigderivation.KindlingsConfigWriter.LogDerivation] =
      Type.of[hearth.kindlings.pureconfigderivation.KindlingsConfigWriter.LogDerivation]
    val ConfigValue: Type.Lazy[ConfigValue] = Type.Lazy(Type.of[ConfigValue])
    val PureConfig: Type.Lazy[PureConfig] = Type.Lazy(Type.of[PureConfig])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val ArrayString: Type.Lazy[Array[String]] = Type.Lazy(Type.of[Array[String]])
    val StringToString: Type.Lazy[String => String] = Type.Lazy(Type.of[String => String])
    val OptionString: Type.Lazy[Option[String]] = Type.Lazy(Type.of[Option[String]])
    val ConfigKey: Type.Lazy[configKey] = Type.Lazy(Type.of[configKey])
    val TransientField: Type.Lazy[transientField] = Type.Lazy(Type.of[transientField])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val Long: Type.Lazy[Long] = Type.Lazy(Type.of[Long])
    val Double: Type.Lazy[Double] = Type.Lazy(Type.of[Double])
    val Boolean: Type.Lazy[Boolean] = Type.Lazy(Type.of[Boolean])
    val Float: Type.Lazy[Float] = Type.Lazy(Type.of[Float])
    val Short: Type.Lazy[Short] = Type.Lazy(Type.of[Short])
    val Byte: Type.Lazy[Byte] = Type.Lazy(Type.of[Byte])
    val Product: Type.Lazy[Product] = Type.Lazy(Type.of[Product])

    def kindlingsProductHintType[A: Type]: Type[KindlingsProductHint[A]] =
      Type.of[KindlingsProductHint[A]]

    def fieldCoproductHintType[A: Type]: Type[KindlingsCoproductHint.Field[A]] =
      Type.of[KindlingsCoproductHint.Field[A]]

    def wrappedCoproductHintType[A: Type]: Type[KindlingsCoproductHint.Wrapped[A]] =
      Type.of[KindlingsCoproductHint.Wrapped[A]]

    val Any: Type[Any] = Type.of[Any]

    def firstSuccessCoproductHintType[A: Type]: Type[KindlingsCoproductHint.FirstSuccess[A]] =
      Type.of[KindlingsCoproductHint.FirstSuccess[A]]
  }
}
