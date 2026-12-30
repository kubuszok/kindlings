package hearth.kindlings.catsderivation.internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.catsderivation.LogDerivation

@CrossMacroBundle
trait EqMacrosImpl
    extends StrictDerivationSupport
    with hearth.kindlings.derivation.compiletime.UserInstances
    with rules.EqDerivationPolicyRuleImpl
    with rules.EqUseCachedRuleImpl
    with rules.EqUseImplicitRuleImpl
    with rules.EqBuiltInRuleImpl
    with rules.EqValueTypeRuleImpl
    with rules.EqOptionRuleImpl
    with rules.EqCollectionRuleImpl
    with rules.EqSingletonRuleImpl
    with rules.EqCaseClassRuleImpl
    with rules.EqEnumRuleImpl
    with InstanceScopeSupport
    with CatsDerivationTimeout { this: MacroCommons & StdExtensions =>

  /** `cats.kernel.Eq.derived`: an extension of the companion, whose value the derivation does not need. */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveEqViaCompanion[A: Type](companion: Expr[cats.kernel.Eq.type]): Expr[cats.kernel.Eq[A]] = deriveEq[A]

  @scala.annotation.nowarn("msg=is never used")
  def deriveEq[A: Type]: Expr[cats.kernel.Eq[A]] = {
    val macroName = "Eq.derived"
    implicit val EqA: Type[cats.kernel.Eq[A]] = EqTypes.Eq[A]
    implicit val BooleanType: Type[Boolean] = EqTypes.Boolean
    val selfType: Option[??] = Some(Type[A].as_??)

    deriveEqFromCtxAndAdaptForEntrypoint[A, cats.kernel.Eq[A]](macroName, selfType) { call =>
      Expr.quote {
        hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories.eqInstance[A] { (x: A, y: A) =>
          val _ = x
          val _ = y
          Expr.splice(call(Expr.quote(x), Expr.quote(y)))
        }
      }
    }
  }

  private def deriveEqFromCtxAndAdaptForEntrypoint[A: Type, Out: Type](macroName: String, selfType: Option[??])(
      adapt: ((Expr[A], Expr[A]) => Expr[Boolean]) => Expr[Out]
  ): Expr[Out] = {
    implicit val BooleanType: Type[Boolean] = EqTypes.Boolean
    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended."
      )

    Log
      .namedScope(s"Deriving Eq[${Type[A].prettyPrint}] at: ${Environment.currentPosition.prettyPrint}") {
        val cache = ValDefsCache.mlocal
        for {
          _ <- Environment.loadStandardExtensions().toMIO(allowFailures = false)
          call <- instanceScopedDef2[A, A, Boolean](cache, s"eqv_${Type[A].shortName}_instance") { (x, y) =>
            deriveEqRecursively[A](using EqCtx(Type[A], x, y, cache, selfType))
          }
          cacheState <- cache.get
        } yield cacheState.toValDefs.use(_ => adapt(call))
      }
      .flatTap(result => Log.info(s"Derived final result: ${result.prettyPrint}"))
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogEqDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogEqDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.catsderivation.debug.logDerivationForCatsDerivation"
        if (errorLogs.nonEmpty)
          s"Macro derivation failed:\n$errorsRendered\nlogs:\n${hearth.kindlings.derivation.compiletime.DerivationErrorRendering.withoutAnsiCodes(errorLogs)}\n$hint"
        else
          s"Macro derivation failed:\n$errorsRendered\n$hint"
      }
  }

  // Context for Eq derivation - carries two values to compare

  final case class EqCtx[A](
      tpe: Type[A],
      x: Expr[A],
      y: Expr[A],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??]
  ) {
    def nest[B: Type](newX: Expr[B], newY: Expr[B]): EqCtx[B] = EqCtx(Type[B], newX, newY, cache, derivedType)
  }
  object EqCtx {
    def from[A: Type](x: Expr[A], y: Expr[A], derivedType: Option[??]): EqCtx[A] =
      EqCtx(Type[A], x, y, ValDefsCache.mlocal, derivedType)
  }

  def eqctx[A](implicit A: EqCtx[A]): EqCtx[A] = A
  implicit def eqCtxType[A: EqCtx]: Type[A] = eqctx.tpe

  abstract class EqDerivationRule(val name: String) extends Rule {
    def apply[A: EqCtx]: MIO[Rule.Applicability[Expr[Boolean]]]
  }

  // Recursive derivation

  def deriveEqRecursively[A: EqCtx]: MIO[Expr[Boolean]] =
    Log.namedScope(s"Deriving Eq for ${Type[A].prettyPrint}") {
      Rules(
        EqUseCachedRule,
        EqUseImplicitRule,
        EqDerivationPolicyRule,
        EqBuiltInRule,
        EqValueTypeRule,
        EqOptionRule,
        EqCollectionRule,
        EqSingletonRule,
        EqCaseClassRule,
        EqEnumRule
      )(_[A]).flatMap {
        case Right(result) =>
          Log.info(s"Derived Eq for ${Type[A].prettyPrint}") >> MIO.pure(result)
        case Left(reasons) =>
          val reasonsStrings = reasons.toListMap
            .removed(EqUseCachedRule)
            .view
            .map { case (rule, reasons) =>
              if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
              else s" - ${rule.name}: ${reasons.mkString(", ")}"
            }
            .toList
          val err = EqDerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
          Log.error(err.message) >> MIO.fail(err)
      }
    }

  // Types

  protected object EqTypes {
    def Eq: Type.Ctor1[cats.kernel.Eq] = Type.Ctor1.of[cats.kernel.Eq]
    val Boolean: Type.Lazy[Boolean] = Type.Lazy(Type.of[Boolean])
    val Byte: Type.Lazy[Byte] = Type.Lazy(Type.of[Byte])
    val Short: Type.Lazy[Short] = Type.Lazy(Type.of[Short])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val Long: Type.Lazy[Long] = Type.Lazy(Type.of[Long])
    val Float: Type.Lazy[Float] = Type.Lazy(Type.of[Float])
    val Double: Type.Lazy[Double] = Type.Lazy(Type.of[Double])
    val Char: Type.Lazy[Char] = Type.Lazy(Type.of[Char])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val LogDerivation: Type[hearth.kindlings.catsderivation.LogDerivation] =
      Type.of[hearth.kindlings.catsderivation.LogDerivation]
  }

  def shouldWeLogEqDerivation: Boolean = {
    implicit val LogDerivationType: Type[LogDerivation] = EqTypes.LogDerivation
    def logDerivationImported = Expr.summonImplicit[LogDerivation].isDefined
    def logDerivationSetGlobally = (for {
      data <- Environment.typedSettings.toOption
      catsDerivation <- data.get("catsDerivation")
      shouldLog <- catsDerivation.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
    logDerivationImported || logDerivationSetGlobally
  }
}

sealed private[compiletime] trait EqDerivationError extends util.control.NoStackTrace with Product with Serializable {
  def message: String
  override def getMessage(): String = message
}
private[compiletime] object EqDerivationError {
  final case class UnsupportedType(tpeName: String, reasons: List[String]) extends EqDerivationError {
    override def message: String =
      s"The type $tpeName was not handled by any Eq derivation rule:\n${reasons.mkString("\n")}"
  }
  final case class NoChildrenInSealedTrait(tpeName: String) extends EqDerivationError {
    override def message: String = s"The type $tpeName does not have any children!"
  }
}
