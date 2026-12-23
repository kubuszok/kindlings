package hearth.kindlings.scalacheckderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import org.scalacheck.{Arbitrary, Gen}

trait ArbitraryMacrosImpl
    extends hearth.kindlings.derivation.compiletime.DerivationTimeout
    with hearth.kindlings.derivation.compiletime.UserInstances
    with ScalacheckDerivationPolicy
    with hearth.kindlings.derivation.compiletime.MethodFolds
    with ScalacheckCollectionSupport
    with ScalacheckFunctionSupport
    with ScalacheckLiteralSupport
    with rules.ArbitraryHandleAsLiteralTypeRuleImpl
    with rules.ArbitraryUseCachedRuleImpl
    with rules.ArbitraryUseImplicitRuleImpl
    with rules.ArbitraryBuiltInRuleImpl
    with rules.ArbitraryHandleAsValueTypeRuleImpl
    with rules.ArbitraryHandleAsOptionRuleImpl
    with rules.ArbitraryHandleAsMapRuleImpl
    with rules.ArbitraryHandleAsCollectionRuleImpl
    with rules.ArbitraryHandleAsFunctionRuleImpl
    with rules.ArbitraryHandleAsSingletonRuleImpl
    with rules.ArbitraryHandleAsCaseClassRuleImpl
    with rules.ArbitraryHandleAsEnumRuleImpl
    with rules.ArbitraryDerivationPolicyRuleImpl {
  // Arbitrary and Cogen derivation are mixed into the same macro bundle, so that e.g. `Arbitrary[A => B]` can derive the
  // `Cogen[A]` it needs (and `Cogen[A => B]` the `Arbitrary[A]`) within a single expansion, sharing one `ValDefsCache`.
  this: MacroCommons & StdExtensions & LoadStandardExtensionsOnce & CogenMacrosImpl =>

  // Entrypoint
  @scala.annotation.nowarn("msg=is never used")
  def deriveArbitrary[A: Type]: Expr[Arbitrary[A]] = {
    val macroName = "DeriveArbitrary.derived"
    implicit val ArbitraryA: Type[Arbitrary[A]] = ArbitraryTypes.Arbitrary[A]
    implicit val GenA: Type[Gen[A]] = ArbitraryTypes.Gen[A]

    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          "Provide an explicit type parameter, e.g.: DeriveArbitrary.derived[MyType]\n" +
          "or add a type ascription to the result variable."
      )

    Log
      .namedScope(s"Deriving $macroName[${Type[A].prettyPrint}] at: ${Environment.currentPosition.prettyPrint}") {
        MIO.scope {
          val selfType: Option[??] = Some(Type[A].as_??)

          // Step 1: Run derivation once to populate cache
          val ctx = ArbitraryCtx.from[A](derivedType = selfType)
          val derived = runSafe {
            for {
              _ <- ensureStandardExtensionsLoaded()
              result <- deriveArbitraryRecursively[A](using ctx)
            } yield result
          }

          // Step 2: Get the cached helper reference and cache
          val helperOpt = runSafe(ctx.getHelper[A])
          val cache = runSafe(ctx.cache.get)

          // Step 3: Wrap cached defs around the Arbitrary instance
          cache.toValDefs.use { _ =>
            val genExpr: Expr[Gen[A]] = helperOpt match {
              case Some(helper) =>
                // Call the cached helper method
                helper(Expr.quote(()))
              case None =>
                // Types handled without a cached helper for `A` itself (options, collections, sealed traits) use the
                // derived expression as is: deriving it again in a fresh context emitted every cached def twice
                // (unused duplicates, an error on Scala 2).
                derived
            }

            Expr.quote {
              _root_.org.scalacheck.Arbitrary(Expr.splice(genExpr))
            }
          }
        }
      }
      .flatTap(result => Log.info(s"Derived final result: ${result.prettyPrint}"))
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogArbitraryDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogArbitraryDerivation) RenderFrom(Log.Level.Info) else DontRender,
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

  // Context

  final case class ArbitraryCtx[A](
      tpe: Type[A],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??]
  ) {
    def nest[B: Type]: ArbitraryCtx[B] =
      ArbitraryCtx(Type[B], cache, derivedType)

    def getHelper[B: Type]: MIO[Option[Expr[Unit] => Expr[Gen[B]]]] = {
      implicit val UnitT: Type[Unit] = ArbitraryTypes.Unit
      implicit val GenB: Type[Gen[B]] = ArbitraryTypes.Gen[B]
      cache.get1Ary[Unit, Gen[B]]("cached-arbitrary-method")
    }
  }

  object ArbitraryCtx {
    def from[A: Type](derivedType: Option[??]): ArbitraryCtx[A] =
      ArbitraryCtx(Type[A], ValDefsCache.mlocal, derivedType)
  }

  def arbctx[A](implicit A: ArbitraryCtx[A]): ArbitraryCtx[A] = A
  implicit def arbitraryCtxType[A: ArbitraryCtx]: Type[A] = arbctx.tpe

  abstract class ArbitraryDerivationRule(val name: String) extends Rule {
    def apply[A: ArbitraryCtx]: MIO[Rule.Applicability[Expr[Gen[A]]]]
  }

  // Recursive derivation

  def deriveArbitraryRecursively[A: ArbitraryCtx]: MIO[Expr[Gen[A]]] =
    Log.namedScope(s"Deriving Arbitrary for ${Type[A].prettyPrint}") {
      Rules(
        ArbitraryUseCachedRule,
        ArbitraryUseImplicitRule,
        ArbitraryDerivationPolicyRule,
        ArbitraryBuiltInRule,
        ArbitraryHandleAsValueTypeRule,
        ArbitraryHandleAsOptionRule,
        ArbitraryHandleAsMapRule,
        ArbitraryHandleAsCollectionRule,
        ArbitraryHandleAsFunctionRule,
        ArbitraryHandleAsFutureOrGenRule,
        ArbitraryHandleAsLiteralTypeRule,
        ArbitraryHandleAsSingletonRule,
        ArbitraryHandleAsCaseClassRule,
        ArbitraryHandleAsEnumRule
      )(_[A]).flatMap {
        case Right(result) =>
          Log.info(s"Derived Arbitrary for ${Type[A].prettyPrint}") >> MIO.pure(result)
        case Left(reasons) =>
          val reasonsStrings = reasons.toListMap
            .removed(ArbitraryUseCachedRule)
            .view
            .map { case (rule, reasons) =>
              if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
              else s" - ${rule.name}: ${reasons.mkString(", ")}"
            }
            .toList
          val err = ArbitraryDerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
          Log.error(err.message) >> MIO.fail(err)
      }
    }

  /** The types a value of `tpe` is made of: the elements of a collection, map or `Option` (not the structure of e.g.
    * `::`, which would make every `List` look recursive), otherwise the type arguments and the fields of a case class
    * or the subtypes of a sealed hierarchy.
    */
  private def componentTypes(tpe: ??): List[??] = {
    import tpe.Underlying as T
    val typeArgs = Type.typeArguments[T]
    Type[T] match {
      case IsCollection(_) | IsMap(_) | IsOption(_) => typeArgs
      case _                                        =>
        typeArgs ++ (CaseClass.parse[T].toOption match {
          case Some(caseClass) => caseClass.primaryConstructor.totalParameters.flatten.map(_._2.tpe)
          case None => Enum.parse[T].toOption.toList.flatMap(_.directChildren.toList.map(_._2.Underlying.as_??))
        })
    }
  }

  /** Whether `tpe` can contain a value of `target`: it is `target`, or (up to a bounded depth) one of the types it is
    * made of can.
    */
  protected def mentionsType(tpe: ??, target: ??, visited: Set[String], depth: Int): Boolean = {
    import tpe.Underlying as T
    import target.Underlying as Target
    val key = Type[T].plainPrint
    if (Type[T] =:= Type[Target]) true
    else if (visited(key) || depth > 8) false
    else componentTypes(tpe).exists(mentionsType(_, target, visited + key, depth + 1))
  }

  /** Whether a value of `tpe` can contain another value of `tpe` (it is on a cycle of the type graph): a container
    * whose elements cannot is generated exactly like ScalaCheck's own instance, one whose elements can needs the size
    * to shrink with depth so that generation terminates.
    */
  protected def canContainItself(tpe: ??): Boolean = {
    import tpe.Underlying as T
    componentTypes(tpe).exists(mentionsType(_, tpe, Set(Type[T].plainPrint), 1))
  }

  protected object ArbitraryTypes {
    def Arbitrary: Type.Ctor1[org.scalacheck.Arbitrary] = Type.Ctor1.of[org.scalacheck.Arbitrary]
    def Gen: Type.Ctor1[org.scalacheck.Gen] = Type.Ctor1.of[org.scalacheck.Gen]
    val Unit: Type.Lazy[Unit] = Type.Lazy(Type.of[Unit])
    val Any: Type.Lazy[Any] = Type.Lazy(Type.of[Any])
    val ListAny: Type.Lazy[List[Any]] = Type.Lazy(Type.of[List[Any]])
    val ArrayAny: Type.Lazy[Array[Any]] = Type.Lazy(Type.of[Array[Any]])
    val ListGenAny: Type.Lazy[List[org.scalacheck.Gen[Any]]] = Type.Lazy(Type.of[List[org.scalacheck.Gen[Any]]])
    val LogDerivation: Type[hearth.kindlings.scalacheckderivation.LogDerivation] =
      Type.of[hearth.kindlings.scalacheckderivation.LogDerivation]
  }

  def shouldWeLogArbitraryDerivation: Boolean = {
    implicit val LogDerivationType: Type[hearth.kindlings.scalacheckderivation.LogDerivation] =
      ArbitraryTypes.LogDerivation
    Expr.summonImplicit[hearth.kindlings.scalacheckderivation.LogDerivation].isDefined || (for {
      data <- Environment.typedSettings.toOption
      cd <- data.get("scalacheckDerivation")
      shouldLog <- cd.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)
  }
}

sealed private[compiletime] trait ArbitraryDerivationError
    extends util.control.NoStackTrace
    with Product
    with Serializable {
  def message: String
  override def getMessage(): String = message
}

private[compiletime] object ArbitraryDerivationError {
  final case class UnsupportedType(tpeName: String, reasons: List[String]) extends ArbitraryDerivationError {
    override def message: String =
      s"The type $tpeName was not handled by any Arbitrary derivation rule:\n${reasons.mkString("\n")}"
  }
  final case class EnumHasNoCases(tpeName: String) extends ArbitraryDerivationError {
    override def message: String = s"Enum $tpeName has no cases"
  }
  final case class CannotConstructType(tpeName: String, reason: String) extends ArbitraryDerivationError {
    override def message: String = s"Cannot construct $tpeName: $reason"
  }
}
