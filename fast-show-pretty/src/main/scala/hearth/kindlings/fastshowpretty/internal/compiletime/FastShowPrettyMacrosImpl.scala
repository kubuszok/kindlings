package hearth.kindlings.fastshowpretty.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.fastshowpretty.{FastShowPretty, RenderConfig}

@CrossMacroBundle
trait FastShowPrettyMacrosImpl
    extends hearth.kindlings.derivation.compiletime.DerivationTimeout
    with hearth.kindlings.derivation.compiletime.UserInstances
    with hearth.kindlings.derivation.compiletime.DerivationPolicy
    with AnnotationSupport
    with rules.FastShowPrettyUseCachedDefWhenAvailableRuleImpl
    with rules.FastShowPrettyUseImplicitWhenAvailableRuleImpl
    with rules.FastShowPrettyUseBuiltInSupportRuleImpl
    with rules.FastShowPrettyHandleAsValueTypeRuleImpl
    with rules.FastShowPrettyHandleAsOptionRuleImpl
    with rules.FastShowPrettyHandleAsMapRuleImpl
    with rules.FastShowPrettyHandleAsCollectionRuleImpl
    with rules.FastShowPrettyHandleAsNamedTupleRuleImpl
    with rules.FastShowPrettyHandleAsSingletonRuleImpl
    with rules.FastShowPrettyHandleAsCaseClassRuleImpl
    with rules.FastShowPrettyHandleAsEnumRuleImpl
    with rules.FastShowPrettyDerivationPolicyRuleImpl { this: MacroCommons & StdExtensions =>

  override protected def derivationSettingsNamespace: String = "fastShowPrettyDerivation"

  // Derivation policy (issue kubuszok/kindlings#85)

  // $COVERAGE-OFF$
  override protected def derivationPolicyTypeClassName: String = "FastShowPretty"
  // $COVERAGE-ON$

  override protected def derivationOptInImportHint: String =
    "import hearth.kindlings.fastshowpretty.policy.allowDerivationForFastShowPretty"

  override protected def derivationOptInMarker: Option[Expr_??] = {
    implicit val AllowDerivation: Type[FastShowPretty.AllowDerivation] = Types.AllowDerivation
    Expr.summonImplicit[FastShowPretty.AllowDerivation].toOption.map(_.as_??)
  }

  // Entrypoints to the macro

  def deriveInline[A: Type](valueExpr: Expr[A], configExpr: Expr[RenderConfig]): Expr[String] = {
    implicit val StringBuilder: Type[StringBuilder] = Types.StringBuilder
    implicit val RenderConfig: Type[RenderConfig] = Types.RenderConfig
    implicit val String: Type[String] = Types.String
    implicit val Int: Type[Int] = Types.Int

    deriveFromCtxAndAdaptForEntrypoint[A, String]("FastShowPretty.render") { fromCtx =>
      ValDefs.createVal[StringBuilder](Expr.quote(new StringBuilder)).use { sbVal =>
        ValDefs.createVal[A](valueExpr).use { valueVal =>
          ValDefs.createVal[RenderConfig](configExpr).use { configVal =>
            ValDefs.createVal[Int](Expr.quote(Expr.splice(configVal).startLevel)).use { levelVal =>
              Expr.quote {
                val _ = Expr.splice(sbVal)
                val _ = Expr.splice(valueVal)
                val _ = Expr.splice(configVal)
                val _ = Expr.splice(levelVal)
                Expr
                  .splice(fromCtx(DerivationCtx.from(sbVal, valueVal, configVal, levelVal, derivedType = None)))
                  .toString
              }
            }
          }
        }
      }
    }
  }

  def deriveTypeClass[A: Type]: Expr[FastShowPretty[A]] = {
    implicit val FastShowPretty: Type[FastShowPretty[A]] = Types.FastShowPretty[A]
    implicit val RenderConfigType: Type[RenderConfig] = Types.RenderConfig
    val selfType: Option[??] = Some(Type[A].as_??)

    deriveFromCtxAndAdaptForEntrypoint[A, FastShowPretty[A]]("FastShowPretty.derived") { fromCtx =>
      Expr.quote {
        hearth.kindlings.fastshowpretty.internal.runtime.FastShowPrettyFactories.instance[A] {
          (sb: StringBuilder, config: RenderConfig, level: Int, value: A) =>
            val _ = sb
            val _ = config
            val _ = level
            val _ = value
            Expr.splice {
              fromCtx(
                DerivationCtx.from(
                  Expr.quote(sb),
                  Expr.quote(value),
                  Expr.quote(config),
                  Expr.quote(level),
                  derivedType = selfType
                )
              )
            }
        }
      }
    }
  }

  // Handles logging, error reporting and prepending "cached" defs and vals to the result.
  // We used a continuation passing style, to allow sharing the same code between:
  //  - the case that inlines the whole logic to return a String, and
  //  - the case that returns a FastShowPretty instance.

  def deriveFromCtxAndAdaptForEntrypoint[A: Type, Out: Type](macroName: String)(
      provideCtxAndAdapt: (DerivationCtx[A] => Expr[StringBuilder]) => Expr[Out]
  ): Expr[Out] = {
    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          s"Provide an explicit type parameter, e.g.: $macroName[MyType](...)\n" +
          "or add a type ascription to the result variable."
      )
    Log
      .namedScope(
        s"Deriving the value ${Type[A].prettyPrint} for ${Type[Out].prettyPrint} at: ${Environment.currentPosition.prettyPrint}"
      ) {
        MIO.scope {
          val fromCtx: (DerivationCtx[A] => Expr[StringBuilder]) = (ctx: DerivationCtx[A]) =>
            runSafe {
              for {
                // Enables usage of IsCollection, IsMap, etc.
                _ <- Environment.loadStandardExtensions().toMIO(allowFailures = false)
                result <- deriveResultRecursively[A](using ctx)
                cache <- ctx.cache.get
              } yield cache.toValDefs.use(_ => result)
            }

          provideCtxAndAdapt(fromCtx)
        }
      }
      .flatTap { result =>
        Log.info(s"Derived final result for: ${result.prettyPrint}")
      }
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.fastshowpretty.debug.logDerivationForFastShowPretty or scalac option -Xmacro-settings:fastShowPrettyDerivation.logDerivation=true"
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

  /** Enables logging if we either:
    *   - import [[hearth.kindlings.fastshowpretty.debug.logDerivationForFastShowPretty]] in the scope
    *   - have set scalac option `-Xmacro-settings:fastShowPrettyDerivation.logDerivation=true` (the namespace shared
    *     with the timeout and the derivation policy; the pre-0.4.1 `fastShowPretty.logDerivation=true` is still
    *     accepted)
    */
  def shouldWeLogDerivation: Boolean = {
    implicit val LogDerivation: Type[FastShowPretty.LogDerivation] = Types.LogDerivation
    def logDerivationImported = Expr.summonImplicit[FastShowPretty.LogDerivation].isDefined

    def logDerivationSetGlobally = Environment.typedSettings.toOption.exists { data =>
      (derivationSettingsNamespace :: "fastShowPretty" :: Nil).exists { namespace =>
        data.get(namespace).flatMap(_.get("logDerivation")).flatMap(_.asBoolean).getOrElse(false)
      }
    }

    logDerivationImported || logDerivationSetGlobally
  }

  // Context utilities - instead of passing around multiple types, expressions, helpers,
  // maybe some config options in the future - we can just pass around a single context object.
  // If we would have to pass more things, we can just modify it instead of changing every single method signature.

  final case class DerivationCtx[A](
      tpe: Type[A],
      sb: Expr[StringBuilder],
      value: Expr[A],
      config: Expr[RenderConfig],
      level: Expr[Int],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??]
  ) {

    def nest[B: Type](newValue: Expr[B]): DerivationCtx[B] = copy[B](
      tpe = Type[B],
      value = newValue
    )

    def nestInCache(
        newSb: Expr[StringBuilder],
        newValue: Expr[A],
        newConfig: Expr[RenderConfig],
        newLevel: Expr[Int]
    ): DerivationCtx[A] = copy(
      sb = newSb,
      value = newValue,
      config = newConfig,
      level = newLevel
    )

    def incrementLevel: DerivationCtx[A] = copy(
      level = Expr.quote(Expr.splice(level) + 1)
    )

    // Let us reuse type class instance by "caching" it in a lazy val.
    def getInstance[B: Type]: MIO[Option[Expr[FastShowPretty[B]]]] = {
      implicit val FastShowPrettyB: Type[FastShowPretty[B]] = Types.FastShowPretty[B]
      cache.get0Ary[FastShowPretty[B]]("cached-fast-show-pretty-instance")
    }
    def setInstance[B: Type](instance: Expr[FastShowPretty[B]]): MIO[Unit] = {
      implicit val FastShowPrettyB: Type[FastShowPretty[B]] = Types.FastShowPretty[B]
      Log.info(s"Caching FastShowPretty instance for ${Type[B].prettyPrint}") >>
        cache.buildCachedWith(
          "cached-fast-show-pretty-instance",
          ValDefBuilder.ofLazy[FastShowPretty[B]](s"instance_${Type[B].shortName}")
        )(_ => instance)
    }

    // Let us reuse code derived for some type, by putting all: case class handling or enum handling into a local def.
    def getHelper[B: Type]
        : MIO[Option[(Expr[StringBuilder], Expr[RenderConfig], Expr[Int], Expr[B]) => Expr[StringBuilder]]] = {
      implicit val StringBuilderT: Type[StringBuilder] = Types.StringBuilder
      implicit val RenderConfigT: Type[RenderConfig] = Types.RenderConfig
      implicit val IntT: Type[Int] = Types.Int
      cache.get4Ary[StringBuilder, RenderConfig, Int, B, StringBuilder]("cached-render-method")
    }
    def setHelper[B: Type](
        helper: (Expr[StringBuilder], Expr[RenderConfig], Expr[Int], Expr[B]) => MIO[Expr[StringBuilder]]
    ): MIO[Unit] = {
      implicit val StringBuilderT: Type[StringBuilder] = Types.StringBuilder
      implicit val RenderConfigT: Type[RenderConfig] = Types.RenderConfig
      implicit val IntT: Type[Int] = Types.Int
      val defBuilder =
        ValDefBuilder.ofDef4[StringBuilder, RenderConfig, Int, B, StringBuilder](s"render_${Type[B].shortName}")
      for {
        _ <- Log.info(s"Forward-declaring render helper for ${Type[B].prettyPrint}")
        _ <- cache.forwardDeclare("cached-render-method", defBuilder)
        _ <- MIO.scope {
          runSafe(cache.buildCachedWith("cached-render-method", defBuilder) { case (_, (sb, config, level, value)) =>
            runSafe(helper(sb, config, level, value))
          })
        }
        _ <- Log.info(s"Defined render helper for ${Type[B].prettyPrint}")
      } yield ()
    }

    override def toString: String =
      s"render[${tpe.prettyPrint}](sb = ${sb.prettyPrint}, config = ${config.prettyPrint}, level = ${level.prettyPrint})(value = ${value.prettyPrint})"
  }
  object DerivationCtx {

    def from[A: Type](
        sb: Expr[StringBuilder],
        value: Expr[A],
        config: Expr[RenderConfig],
        level: Expr[Int],
        derivedType: Option[??]
    ): DerivationCtx[A] = DerivationCtx(
      tpe = Type[A],
      sb = sb,
      value = value,
      config = config,
      level = level,
      cache = ValDefsCache.mlocal,
      derivedType = derivedType
    )
  }

  def ctx[A](implicit A: DerivationCtx[A]): DerivationCtx[A] = A

  implicit def currentValueType[A: DerivationCtx]: Type[A] = ctx.tpe

  abstract class DerivationRule(val name: String) extends Rule {

    def apply[A: DerivationCtx]: MIO[Rule.Applicability[Expr[StringBuilder]]]
  }

  // Reusable components

  protected object Types {

    def FastShowPretty: Type.Ctor1[FastShowPretty] = Type.Ctor1.of[FastShowPretty]
    val LogDerivation: Type[hearth.kindlings.fastshowpretty.FastShowPretty.LogDerivation] =
      Type.of[hearth.kindlings.fastshowpretty.FastShowPretty.LogDerivation]
    val AllowDerivation: Type[hearth.kindlings.fastshowpretty.FastShowPretty.AllowDerivation] =
      Type.of[hearth.kindlings.fastshowpretty.FastShowPretty.AllowDerivation]
    val StringBuilder: Type.Lazy[StringBuilder] = Type.Lazy(Type.of[StringBuilder])
    val RenderConfig: Type.Lazy[RenderConfig] = Type.Lazy(Type.of[RenderConfig])

    val Boolean: Type.Lazy[Boolean] = Type.Lazy(Type.of[Boolean])
    val Byte: Type.Lazy[Byte] = Type.Lazy(Type.of[Byte])
    val Short: Type.Lazy[Short] = Type.Lazy(Type.of[Short])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val Long: Type.Lazy[Long] = Type.Lazy(Type.of[Long])
    val Float: Type.Lazy[Float] = Type.Lazy(Type.of[Float])
    val Double: Type.Lazy[Double] = Type.Lazy(Type.of[Double])
    val Char: Type.Lazy[Char] = Type.Lazy(Type.of[Char])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val Product: Type.Lazy[Product] = Type.Lazy(Type.of[Product])
    val SensitiveData: Type[hearth.kindlings.fastshowpretty.annotations.sensitiveData] =
      Type.of[hearth.kindlings.fastshowpretty.annotations.sensitiveData]
  }

  // The actual derivation logic in the form of DerivationCtx[A] ?=> MIO[Expr[StringBuilder]].

  def deriveResultRecursively[A: DerivationCtx]: MIO[Expr[StringBuilder]] =
    ctx.getHelper[A].flatMap {
      case Some(helperCall) =>
        Log.info(s"Found cached render helper for ${Type[A].prettyPrint}") >>
          MIO.pure(helperCall(ctx.sb, ctx.config, ctx.level, ctx.value))
      case None =>
        ctx.getInstance[A].flatMap {
          case Some(instance) =>
            Log.info(s"Found cached instance for ${Type[A].prettyPrint}") >>
              MIO.pure(Expr.quote {
                Expr
                  .splice(instance)
                  .render(Expr.splice(ctx.sb), Expr.splice(ctx.config), Expr.splice(ctx.level))(Expr.splice(ctx.value))
              })
          case None =>
            tryInlineLeafType[A].flatMap {
              case Some(result) => MIO.pure(result)
              case None         =>
                ctx.setHelper[A] { (sb, config, level, value) =>
                  deriveResultRecursivelyViaRules[A](using ctx.nestInCache(sb, value, config, level))
                } >> ctx.getHelper[A].flatMap {
                  case Some(helperCall) => MIO.pure(helperCall(ctx.sb, ctx.config, ctx.level, ctx.value))
                  case None             =>
                    MIO.fail(new Exception(s"Failed to build render helper for ${Type[A].prettyPrint}"))
                }
            }
        }
    }

  private def tryInlineLeafType[A: DerivationCtx]: MIO[Option[Expr[StringBuilder]]] = {
    implicit val FastShowPrettyA: Type[FastShowPretty[A]] = Types.FastShowPretty[A]
    if (ctx.derivedType.exists(_.Underlying =:= Type[A]))
      MIO.pure(None)
    else
      FastShowPrettyA.summonExprIgnoring().toEither match {
        case Right(_) => MIO.pure(None)
        case Left(_)  =>
          FastShowPrettyUseBuiltInSupportRule[A].flatMap {
            case Rule.Applicability.Matched(result) =>
              Log.info(s"Inlining built-in type ${Type[A].prettyPrint} (no def needed)") >>
                MIO.pure(Some(result))
            case _ => MIO.pure(None)
          }
      }
  }

  private def deriveResultRecursivelyViaRules[A: DerivationCtx]: MIO[Expr[StringBuilder]] =
    Log
      .namedScope(s"Deriving for type ${Type[A].prettyPrint}") {
        Rules(
          FastShowPrettyUseImplicitWhenAvailableRule,
          FastShowPrettyDerivationPolicyRule,
          FastShowPrettyUseBuiltInSupportRule,
          FastShowPrettyHandleAsValueTypeRule,
          FastShowPrettyHandleAsOptionRule,
          FastShowPrettyHandleAsMapRule,
          FastShowPrettyHandleAsCollectionRule,
          FastShowPrettyHandleAsNamedTupleRule,
          FastShowPrettyHandleAsSingletonRule,
          FastShowPrettyHandleAsCaseClassRule,
          FastShowPrettyHandleAsEnumRule
        )(_[A]).flatMap {
          case Right(result) =>
            Log.info(s"Derived result for ${Type[A].prettyPrint}: ${result.prettyPrint}") >>
              MIO.pure(result)
          case Left(reasons) =>
            val reasonsStrings = reasons.toListMap
              // .removed(FastShowPrettyUseCachedDefWhenAvailableRule)
              .view.map { case (rule, reasons) =>
                if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
                else
                  s" - The rule ${rule.name} was not applicable, for the following reasons: ${reasons.mkString(", ")}"
              }.toList
            val err = DerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
            Log.error(err.message) >> MIO.fail(err)
        }
      }
}
