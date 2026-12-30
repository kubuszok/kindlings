package hearth.kindlings.catsderivation.internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.catsderivation.LogDerivation

@CrossMacroBundle
trait ShowMacrosImpl
    extends AnnotationSupport
    with hearth.kindlings.derivation.compiletime.UserInstances
    with StrictDerivationSupport
    with rules.ShowDerivationPolicyRuleImpl
    with rules.ShowUseCachedRuleImpl
    with rules.ShowUseImplicitRuleImpl
    with rules.ShowBuiltInRuleImpl
    with rules.ShowValueTypeRuleImpl
    with rules.ShowOptionRuleImpl
    with rules.ShowMapRuleImpl
    with rules.ShowCollectionRuleImpl
    with rules.ShowSingletonRuleImpl
    with rules.ShowCaseClassRuleImpl
    with rules.ShowEnumRuleImpl
    with InstanceScopeSupport
    with CatsDerivationTimeout { this: MacroCommons & StdExtensions =>

  // Entrypoint

  /** `cats.Show.derived`: an extension of the companion, whose value the derivation does not need. */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveShowViaCompanion[A: Type](companion: Expr[cats.Show.type]): Expr[cats.Show[A]] = deriveShow[A]

  @scala.annotation.nowarn("msg=is never used")
  def deriveShow[A: Type]: Expr[cats.Show[A]] = {
    val macroName = "Show.derived"
    implicit val ShowA: Type[cats.Show[A]] = ShowTypes.Show[A]
    implicit val StringType: Type[String] = ShowTypes.String
    val selfType: Option[??] = Some(Type[A].as_??)

    deriveShowFromCtxAndAdaptForEntrypoint[A, cats.Show[A]](macroName, selfType)(deriveShowRecursively[A](using _)) {
      callShow =>
        Expr.quote {
          hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories.showInstance[A] { (value: A) =>
            val _ = value
            Expr.splice(callShow(Expr.quote(value)))
          }
        }
    }
  }

  // CPS-style entrypoint that handles logging, error reporting and cache

  /** Derives the `show` body once, as a `def` at the instance scope, and lets `adapt` build the instance calling it. */
  protected def deriveShowFromCtxAndAdaptForEntrypoint[A: Type, Out: Type](macroName: String, selfType: Option[??])(
      derive: ShowCtx[A] => MIO[Expr[String]]
  )(
      adapt: (Expr[A] => Expr[String]) => Expr[Out]
  ): Expr[Out] = {
    implicit val StringType: Type[String] = ShowTypes.String
    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          s"Provide an explicit type parameter, e.g.: $macroName[MyType]\n" +
          "or add a type ascription to the result variable."
      )

    Log
      .namedScope(
        s"Deriving ${macroName.stripSuffix(".derived")}[${Type[A].prettyPrint}] at: ${Environment.currentPosition.prettyPrint}"
      ) {
        val cache = ValDefsCache.mlocal
        for {
          _ <- Environment.loadStandardExtensions().toMIO(allowFailures = false)
          callShow <- instanceScopedDef1[A, String](cache, s"show_${Type[A].shortName}_instance") { value =>
            derive(ShowCtx(Type[A], value, cache, selfType))
          }
          cacheState <- cache.get
        } yield cacheState.toValDefs.use(_ => adapt(callShow))
      }
      .flatTap(result => Log.info(s"Derived final result: ${result.prettyPrint}"))
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogShowDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogShowDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.catsderivation.debug.logDerivationForCatsDerivation"
        if (errorLogs.nonEmpty)
          s"Macro derivation failed with the following errors:\n$errorsRendered\nand the following logs:\n${hearth.kindlings.derivation.compiletime.DerivationErrorRendering.withoutAnsiCodes(errorLogs)}\n$hint"
        else
          s"Macro derivation failed with the following errors:\n$errorsRendered\n$hint"
      }
  }

  // Context

  final case class ShowCtx[A](
      tpe: Type[A],
      value: Expr[A],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??]
  ) {
    def nest[B: Type](newValue: Expr[B]): ShowCtx[B] = ShowCtx(Type[B], newValue, cache, derivedType)
  }
  object ShowCtx {
    def from[A: Type](value: Expr[A], derivedType: Option[??]): ShowCtx[A] =
      ShowCtx(Type[A], value, ValDefsCache.mlocal, derivedType)
  }

  def sctx[A](implicit A: ShowCtx[A]): ShowCtx[A] = A
  implicit def showCtxType[A: ShowCtx]: Type[A] = sctx.tpe

  abstract class ShowDerivationRule(val name: String) extends Rule {
    def apply[A: ShowCtx]: MIO[Rule.Applicability[Expr[String]]]
  }

  // Recursive derivation

  def deriveShowRecursively[A: ShowCtx]: MIO[Expr[String]] =
    Log.namedScope(s"Deriving Show for ${Type[A].prettyPrint}") {
      Rules(
        ShowUseCachedRule,
        ShowUseImplicitRule,
        ShowDerivationPolicyRule,
        ShowBuiltInRule,
        ShowValueTypeRule,
        ShowOptionRule,
        ShowMapRule,
        ShowCollectionRule,
        ShowSingletonRule,
        ShowCaseClassRule,
        ShowEnumRule
      )(_[A]).flatMap {
        case Right(result) =>
          Log.info(s"Derived Show for ${Type[A].prettyPrint}: ${result.prettyPrint}") >> MIO.pure(result)
        case Left(reasons) =>
          val reasonsStrings = reasons.toListMap
            .removed(ShowUseCachedRule)
            .view
            .map { case (rule, reasons) =>
              if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
              else s" - The rule ${rule.name} was not applicable: ${reasons.mkString(", ")}"
            }
            .toList
          val err = ShowDerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
          Log.error(err.message) >> MIO.fail(err)
      }
    }

  // Types helper

  protected object ShowTypes {
    def Show: Type.Ctor1[cats.Show] = Type.Ctor1.of[cats.Show]
    val LogDerivation: Type.Lazy[LogDerivation] = Type.Lazy(Type.of[LogDerivation])
    // StrictDerivation type managed by StrictDerivationSupport trait
    val Boolean: Type.Lazy[Boolean] = Type.Lazy(Type.of[Boolean])
    val Byte: Type.Lazy[Byte] = Type.Lazy(Type.of[Byte])
    val Short: Type.Lazy[Short] = Type.Lazy(Type.of[Short])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val Long: Type.Lazy[Long] = Type.Lazy(Type.of[Long])
    val Float: Type.Lazy[Float] = Type.Lazy(Type.of[Float])
    val Double: Type.Lazy[Double] = Type.Lazy(Type.of[Double])
    val Char: Type.Lazy[Char] = Type.Lazy(Type.of[Char])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val SensitiveData: Type[hearth.kindlings.catsderivation.annotations.sensitiveData] =
      Type.of[hearth.kindlings.catsderivation.annotations.sensitiveData]
  }

  def shouldWeLogShowDerivation: Boolean = {
    implicit val LogDerivationType: Type[LogDerivation] = ShowTypes.LogDerivation
    def logDerivationImported = Expr.summonImplicit[LogDerivation].isDefined

    def logDerivationSetGlobally = (for {
      data <- Environment.typedSettings.toOption
      catsDerivation <- data.get("catsDerivation")
      shouldLog <- catsDerivation.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)

    logDerivationImported || logDerivationSetGlobally
  }

}

sealed private[compiletime] trait ShowDerivationError extends util.control.NoStackTrace with Product with Serializable {
  def message: String
  override def getMessage(): String = message
}
private[compiletime] object ShowDerivationError {
  final case class UnsupportedType(tpeName: String, reasons: List[String]) extends ShowDerivationError {
    override def message: String =
      s"The type $tpeName was not handled by any Show derivation rule:\n${reasons.mkString("\n")}"
  }
  final case class NoChildrenInSealedTrait(tpeName: String) extends ShowDerivationError {
    override def message: String =
      s"The type $tpeName does not have any children!"
  }
}
