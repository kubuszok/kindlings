package hearth.kindlings.scalacheckderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import org.scalacheck.Cogen

trait CogenMacrosImpl
    extends hearth.kindlings.derivation.compiletime.DerivationTimeout
    with hearth.kindlings.derivation.compiletime.UserInstances
    with ScalacheckDerivationPolicy
    with ScalacheckCollectionSupport
    with ScalacheckFunctionSupport
    with ScalacheckLiteralSupport
    with rules.CogenHandleAsLiteralTypeRuleImpl
    with rules.CogenUseCachedRuleImpl
    with rules.CogenUseImplicitRuleImpl
    with rules.CogenBuiltInRuleImpl
    with rules.CogenHandleAsValueTypeRuleImpl
    with rules.CogenHandleAsOptionRuleImpl
    with rules.CogenHandleAsMapRuleImpl
    with rules.CogenHandleAsCollectionRuleImpl
    with rules.CogenHandleAsFunctionRuleImpl
    with rules.CogenHandleAsSingletonRuleImpl
    with rules.CogenHandleAsCaseClassRuleImpl
    with rules.CogenHandleAsEnumRuleImpl
    with rules.CogenDerivationPolicyRuleImpl {
  // See ArbitraryMacrosImpl: Arbitrary and Cogen derivation share one macro bundle.
  this: MacroCommons & StdExtensions & LoadStandardExtensionsOnce & ArbitraryMacrosImpl =>

  @scala.annotation.nowarn("msg=is never used")
  def deriveCogen[A: Type]: Expr[Cogen[A]] = {
    val macroName = "DeriveCogen.derived"
    implicit val CogenA: Type[Cogen[A]] = CogenTypes.Cogen[A]

    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          "Provide an explicit type parameter, e.g.: DeriveCogen.derived[MyType]"
      )

    Log
      .namedScope(s"Deriving $macroName[${Type[A].prettyPrint}] at: ${Environment.currentPosition.prettyPrint}") {
        MIO.scope {
          val selfType: Option[??] = Some(Type[A].as_??)
          val ctx = CogenCtx.from[A](derivedType = selfType)
          val derived = runSafe {
            for {
              _ <- ensureStandardExtensionsLoaded()
              result <- deriveCogenRecursively[A](using ctx)
            } yield result
          }
          val helperOpt = runSafe(ctx.getHelper[A])
          val cache = runSafe(ctx.cache.get)

          // Without a helper for `A` itself (e.g. a sealed trait), the derived expression is used as is: deriving it
          // again in a fresh context emitted every cached def twice (unused duplicates, an error on Scala 2).
          cache.toValDefs.use { _ =>
            helperOpt match {
              case Some(helper) => helper(Expr.quote(()))
              case None         => derived
            }
          }
        }
      }
      .flatTap(result => Log.info(s"Derived final result: ${result.prettyPrint}"))
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogCogenDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogCogenDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.scalacheckderivation.debug.logDerivationForScalaCheckDerivation"
        if (errorLogs.nonEmpty)
          s"Macro derivation failed:\n$errorsRendered\nlogs:\n${hearth.kindlings.derivation.compiletime.DerivationErrorRendering.withoutAnsiCodes(errorLogs)}\n$hint"
        else s"Macro derivation failed:\n$errorsRendered\n$hint"
      }
  }

  final case class CogenCtx[A](
      tpe: Type[A],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??]
  ) {
    def nest[B: Type]: CogenCtx[B] = CogenCtx(Type[B], cache, derivedType)

    def getHelper[B: Type]: MIO[Option[Expr[Unit] => Expr[Cogen[B]]]] = {
      implicit val UnitT: Type[Unit] = CogenTypes.Unit
      implicit val CogenB: Type[Cogen[B]] = CogenTypes.Cogen[B]
      cache.get1Ary[Unit, Cogen[B]]("cached-cogen-method")
    }
  }

  object CogenCtx {
    def from[A: Type](derivedType: Option[??]): CogenCtx[A] =
      CogenCtx(Type[A], ValDefsCache.mlocal, derivedType)
  }

  def cogenctx[A](implicit A: CogenCtx[A]): CogenCtx[A] = A
  implicit def cogenCtxType[A: CogenCtx]: Type[A] = cogenctx.tpe

  abstract class CogenDerivationRule(val name: String) extends Rule {
    def apply[A: CogenCtx]: MIO[Rule.Applicability[Expr[Cogen[A]]]]
  }

  def deriveCogenRecursively[A: CogenCtx]: MIO[Expr[Cogen[A]]] =
    Log.namedScope(s"Deriving Cogen for ${Type[A].prettyPrint}") {
      Rules(
        CogenUseCachedRule,
        CogenUseImplicitRule,
        CogenDerivationPolicyRule,
        CogenBuiltInRule,
        CogenHandleAsValueTypeRule,
        CogenHandleAsOptionRule,
        CogenHandleAsMapRule,
        CogenHandleAsCollectionRule,
        CogenHandleAsFunctionRule,
        CogenHandleAsLiteralTypeRule,
        CogenHandleAsSingletonRule,
        CogenHandleAsCaseClassRule,
        CogenHandleAsEnumRule
      )(_[A]).flatMap {
        case Right(result) =>
          Log.info(s"Derived Cogen for ${Type[A].prettyPrint}") >> MIO.pure(result)
        case Left(reasons) =>
          val reasonsStrings = reasons.toListMap
            .removed(CogenUseCachedRule)
            .view
            .map { case (rule, reasons) =>
              if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
              else s" - ${rule.name}: ${reasons.mkString(", ")}"
            }
            .toList
          val err = CogenDerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
          Log.error(err.message) >> MIO.fail(err)
      }
    }

  protected object CogenTypes {
    def Cogen: Type.Ctor1[org.scalacheck.Cogen] = Type.Ctor1.of[org.scalacheck.Cogen]
    val Seed: Type.Lazy[org.scalacheck.rng.Seed] = Type.Lazy(Type.of[org.scalacheck.rng.Seed])
    val Unit: Type.Lazy[Unit] = Type.Lazy(Type.of[Unit])
    val Any: Type.Lazy[Any] = Type.Lazy(Type.of[Any])
    val Long: Type.Lazy[Long] = Type.Lazy(Type.of[Long])
    val LogDerivation: Type[hearth.kindlings.scalacheckderivation.LogDerivation] =
      Type.of[hearth.kindlings.scalacheckderivation.LogDerivation]
  }

  def shouldWeLogCogenDerivation: Boolean = {
    implicit val LogDerivationType: Type[hearth.kindlings.scalacheckderivation.LogDerivation] = CogenTypes.LogDerivation
    Expr.summonImplicit[hearth.kindlings.scalacheckderivation.LogDerivation].isDefined || (for {
      data <- Environment.typedSettings.toOption
      cd <- data.get("scalacheckDerivation")
      shouldLog <- cd.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
  }
}

sealed private[compiletime] trait CogenDerivationError
    extends util.control.NoStackTrace
    with Product
    with Serializable {
  def message: String
  override def getMessage(): String = message
}

private[compiletime] object CogenDerivationError {
  final case class UnsupportedType(tpeName: String, reasons: List[String]) extends CogenDerivationError {
    override def message: String =
      s"The type $tpeName was not handled by any Cogen derivation rule:\n${reasons.mkString("\n")}"
  }
  final case class EnumHasNoCases(tpeName: String) extends CogenDerivationError {
    override def message: String = s"Enum $tpeName has no cases"
  }
}
