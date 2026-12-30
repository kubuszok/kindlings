package hearth.kindlings.catsderivation.internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.catsderivation.LogDerivation

/** Semigroup derivation: combines case class fields pairwise using their Semigroup instances. */
@CrossMacroBundle
trait SemigroupMacrosImpl
    extends StrictDerivationSupport
    with hearth.kindlings.derivation.compiletime.UserInstances
    with rules.SemigroupDerivationPolicyRuleImpl
    with rules.SemigroupUseCachedRuleImpl
    with rules.SemigroupUseImplicitRuleImpl
    with rules.SemigroupBuiltInRuleImpl
    with rules.SemigroupOptionRuleImpl
    with rules.SemigroupCaseClassRuleImpl
    with InstanceScopeSupport
    with CatsDerivationTimeout
    with CatsDerivationErrorSupport {
  this: MacroCommons & StdExtensions =>

  /** `cats.kernel.Semigroup.derived`: an extension of the companion, whose value the derivation does not need. */
  @scala.annotation.nowarn("msg=unused explicit parameter|is never used")
  def deriveSemigroupViaCompanion[A: Type](
      companion: Expr[cats.kernel.Semigroup.type]
  ): Expr[cats.kernel.Semigroup[A]] = deriveSemigroup[A]

  @scala.annotation.nowarn("msg=is never used")
  def deriveSemigroup[A: Type]: Expr[cats.kernel.Semigroup[A]] = {
    val macroName = "Semigroup.derived"
    implicit val SemigroupA: Type[cats.kernel.Semigroup[A]] = SemigroupTypes.Semigroup[A]

    deriveSemigroupEntrypoint[A, cats.kernel.Semigroup[A]](macroName) { doCombine =>
      Expr.quote {
        hearth.kindlings.catsderivation.internal.runtime.CatsDerivationFactories.semigroupInstance[A] { (x: A, y: A) =>
          val _ = x
          val _ = y
          Expr.splice(doCombine(Expr.quote(x), Expr.quote(y)))
        }
      }
    }
  }

  // Context

  final case class SemigroupCtx[A](
      tpe: Type[A],
      x: Expr[A],
      y: Expr[A],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??]
  ) {
    def nest[B: Type](newX: Expr[B], newY: Expr[B]): SemigroupCtx[B] =
      SemigroupCtx(Type[B], newX, newY, cache, derivedType)
  }
  object SemigroupCtx {
    def from[A: Type](x: Expr[A], y: Expr[A], derivedType: Option[??]): SemigroupCtx[A] =
      SemigroupCtx(Type[A], x, y, ValDefsCache.mlocal, derivedType)
  }

  def sgctx[A](implicit A: SemigroupCtx[A]): SemigroupCtx[A] = A
  implicit def semigroupCtxType[A: SemigroupCtx]: Type[A] = sgctx.tpe

  abstract class SemigroupDerivationRule(val name: String) extends Rule {
    def apply[A: SemigroupCtx]: MIO[Rule.Applicability[Expr[A]]]
  }

  // Recursive derivation

  def deriveSemigroupRecursively[A: SemigroupCtx]: MIO[Expr[A]] =
    Log.namedScope(s"Deriving Semigroup for ${Type[A].prettyPrint}") {
      Rules(
        SemigroupUseCachedRule,
        SemigroupUseImplicitRule,
        SemigroupDerivationPolicyRule,
        SemigroupBuiltInRule,
        SemigroupOptionRule,
        SemigroupCaseClassRule
      )(_[A]).flatMap {
        case Right(result) =>
          Log.info(s"Derived Semigroup for ${Type[A].prettyPrint}") >> MIO.pure(result)
        case Left(reasons) =>
          val reasonsStrings = reasons.toListMap
            .removed(SemigroupUseCachedRule)
            .view
            .map { case (rule, reasons) =>
              if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
              else s" - ${rule.name}: ${reasons.mkString(", ")}"
            }
            .toList
          val err = SemigroupDerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
          logDerivationError(err.message) >> MIO.fail(err)
      }
    }

  protected def deriveSemigroupEntrypoint[A: Type, Out: Type](macroName: String)(
      adapt: ((Expr[A], Expr[A]) => Expr[A]) => Expr[Out]
  ): Expr[Out] = {
    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended."
      )

    Log
      .namedScope(s"Deriving $macroName[${Type[A].prettyPrint}] at: ${Environment.currentPosition.prettyPrint}") {
        val selfType: Option[??] = Some(Type[A].as_??)
        val cache = ValDefsCache.mlocal
        for {
          _ <- Environment.loadStandardExtensions().toMIO(allowFailures = false)
          callCombine <- instanceScopedDef2[A, A, A](cache, s"combine_${Type[A].shortName}_instance") { (x, y) =>
            deriveSemigroupRecursively[A](using SemigroupCtx(Type[A], x, y, cache, selfType))
          }
          cacheState <- cache.get
        } yield cacheState.toValDefs.use(_ => adapt(callCombine))
      }
      .flatTap(result => Log.info(s"Derived final result: ${result.prettyPrint}"))
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogSemigroupDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogSemigroupDerivation) RenderFrom(Log.Level.Info) else DontRender,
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

  protected object SemigroupTypes {
    def Semigroup: Type.Ctor1[cats.kernel.Semigroup] = Type.Ctor1.of[cats.kernel.Semigroup]
    val Byte: Type.Lazy[Byte] = Type.Lazy(Type.of[Byte])
    val Short: Type.Lazy[Short] = Type.Lazy(Type.of[Short])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val Long: Type.Lazy[Long] = Type.Lazy(Type.of[Long])
    val Float: Type.Lazy[Float] = Type.Lazy(Type.of[Float])
    val Double: Type.Lazy[Double] = Type.Lazy(Type.of[Double])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val LogDerivation: Type[hearth.kindlings.catsderivation.LogDerivation] =
      Type.of[hearth.kindlings.catsderivation.LogDerivation]
  }

  def shouldWeLogSemigroupDerivation: Boolean = {
    implicit val LogDerivationType: Type[LogDerivation] = SemigroupTypes.LogDerivation
    Expr.summonImplicit[LogDerivation].isDefined || (for {
      data <- Environment.typedSettings.toOption
      cd <- data.get("catsDerivation")
      shouldLog <- cd.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
  }
}

sealed private[compiletime] trait SemigroupDerivationError
    extends util.control.NoStackTrace
    with Product
    with Serializable {
  def message: String
  override def getMessage(): String = message
}
private[compiletime] object SemigroupDerivationError {
  final case class UnsupportedType(tpeName: String, reasons: List[String]) extends SemigroupDerivationError {
    override def message: String =
      s"The type $tpeName was not handled by any Semigroup derivation rule:\n${reasons.mkString("\n")}"
  }
}
