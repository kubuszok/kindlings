package hearth.kindlings.derivation.compiletime

import hearth.MacroCommons
import hearth.fp.effect.*

/** The implicit searches of the "use implicit when available" rules: a user-provided instance always wins over the
  * built-in rules, so how it is searched decides what the derivation does.
  *
  *   - [[summonUserInstance]]: like `Expr.summoning[Inst].ignoring(...)`, but a search that failed because the macro of
  *     a candidate crashed (threw an exception) is told apart from "no instance" (Hearth's
  *     `SummoningResult.isCandidateMacroFailure`, Scala 3 only), so that the rule can fail with the reason instead of
  *     silently deriving the type structurally.
  *   - [[completeUserInstance]]: a user's generic instance (`implicit def enc[A](implicit a: Encoder[A]):
  *     Encoder[Page[A]]`) that is not found only because the instances it needs do not exist yet (`Encoder[Item]` for a
  *     case class `Item` that the derivation would derive) is completed with instances derived by the module, instead
  *     of deriving `Page[Item]` structurally (Hearth's `Expr.summoning[A].withGivens`).
  */
trait UserInstances { this: MacroCommons & DerivationPolicy =>

  /** The outcome of [[summonUserInstance]]. */
  sealed trait UserInstanceSearch[Inst] extends Product with Serializable {

    /** The instance, or why there is none (a crash is reported as "no instance": use [[crashReason]] to fail on it). */
    final def toEither: Either[String, Expr[Inst]] = this match {
      case UserInstanceSearch.Found(instance)   => Right(instance)
      case UserInstanceSearch.NotFound(reason)  => Left(reason)
      case UserInstanceSearch.Crashed(reason)   => Left(reason)
      case UserInstanceSearch.Ambiguous(reason) => Left(reason)
    }

    final def crashReason: Option[String] = this match {
      case UserInstanceSearch.Crashed(reason) => Some(reason)
      case _                                  => None
    }
  }
  object UserInstanceSearch {
    final case class Found[Inst](instance: Expr[Inst]) extends UserInstanceSearch[Inst]
    final case class NotFound[Inst](reason: String) extends UserInstanceSearch[Inst]

    /** The search failed because the macro expansion of a candidate threw an exception. */
    final case class Crashed[Inst](reason: String) extends UserInstanceSearch[Inst]

    /** More than one user-provided instance matches: none of them is used, and deriving the type instead would silently
      * ignore all of them (kubuszok/kindlings#435).
      */
    final case class Ambiguous[Inst](reason: String) extends UserInstanceSearch[Inst]
  }

  private def isAmbiguous(result: SummoningResult[?]): Boolean = result match {
    case SummoningResult.Ambiguous(_) => true
    case _                            => false
  }

  /** Summons `Inst`, ignoring `ignored` (the module's own auto-derivation implicits). */
  protected def summonUserInstance[Inst: Type](ignored: Seq[UntypedMethod]): UserInstanceSearch[Inst] = {
    val result = Expr.summoning[Inst].ignoring(ignored*).resolve
    result.toEither match {
      case Right(instance)                      => UserInstanceSearch.Found(instance)
      case Left(message) if isAmbiguous(result) => UserInstanceSearch.Ambiguous(result.reason.getOrElse(message))
      // On Scala 2 the reason is computed by repeating the search, and it never tells a crashed candidate (the silent
      // search reports it as found, and the compiler reports the exception where it is used): it is not asked for.
      case Left(message) if Environment.isScala3 && result.isCandidateMacroFailure =>
        UserInstanceSearch.Crashed(result.candidateMacroFailure.orElse(result.reason).getOrElse(message))
      case Left(message) => UserInstanceSearch.NotFound(message)
    }
  }

  /** [[summonUserInstance]] for the rules which use a user-provided instance when there is one: the instance, or why
    * there is none (`Left`, the type is then derived), failing the derivation when the search crashed or was ambiguous -
    * deriving the type in either case would silently ignore the instances the user provided.
    */
  protected def summonUserInstanceOrFail[Inst](
      instance: Type[Inst],
      ignored: Seq[UntypedMethod]
  ): MIO[Either[String, Expr[Inst]]] = {
    implicit val Inst: Type[Inst] = instance
    summonUserInstance[Inst](ignored) match {
      case UserInstanceSearch.Found(instance)   => MIO.pure(Right(instance))
      case UserInstanceSearch.NotFound(reason)  => MIO.pure(Left(reason))
      case UserInstanceSearch.Crashed(reason)   => failOnCrashedUserInstance[Inst, Either[String, Expr[Inst]]](reason)
      case UserInstanceSearch.Ambiguous(reason) =>
        failOnAmbiguousUserInstance[Inst, Either[String, Expr[Inst]]](reason)
    }
  }

  /** Fails the derivation of `Inst`: more than one user-provided instance matches it. */
  protected def failOnAmbiguousUserInstance[Inst: Type, Out](reason: String): MIO[Out] =
    Log.error(s"The implicit search for ${Type[Inst].prettyPrint} is ambiguous: $reason") >>
      MIO.fail(new UserInstances.AmbiguousImplicitSearch(Type[Inst].prettyPrint, reason))

  /** Fails the derivation of `Inst`: a candidate implicit crashed while it was searched. */
  protected def failOnCrashedUserInstance[Inst: Type, Out](reason: String): MIO[Out] =
    Log.error(s"The implicit search for ${Type[Inst].prettyPrint} crashed: $reason") >>
      MIO.fail(new UserInstances.CrashedImplicitSearch(Type[Inst].prettyPrint, reason))

  /** Derives the instance of a dependency of a user's generic instance (see [[completeUserInstance]]). */
  trait DependencyInstance[TC[_]] {
    def apply[B: Type]: MIO[Expr[TC[B]]]
  }

  /** A user's generic instance for `A` (a case class, case object, sealed hierarchy or enum with type arguments) whose
    * search failed only because the instances of some of `A`'s type arguments do not exist: those instances are derived
    * with `dependency` (by the module, e.g. as lazy vals of the instance being derived, so recursion through the user's
    * instance works) and the user's instance is built with them. `None` when there is no such instance - the type is
    * then derived as before.
    *
    * Only the type arguments of `A` are offered (not types nested deeper, nor other type classes), and only those that
    * have no instance yet, and only those the found instance actually uses are derived.
    */
  protected def completeUserInstance[TC[_], A: Type](
      typeClass: Type.Ctor1[TC],
      ignored: Seq[UntypedMethod]
  )(dependency: DependencyInstance[TC]): MIO[Option[Expr[TC[A]]]] =
    MIO.pure(()).flatMap { _ =>
      val typeArguments = Type.typeArguments[A]
      if (typeArguments.isEmpty || Type[A].isTuple || !isStructuralDerivationTarget[A])
        MIO.pure(None)
      else
        completeUserInstanceOf[TC, A](typeClass, ignored, typeArguments)(dependency)
    }

  private def completeUserInstanceOf[TC[_], A: Type](
      typeClass: Type.Ctor1[TC],
      ignored: Seq[UntypedMethod],
      typeArguments: List[??]
  )(dependency: DependencyInstance[TC]): MIO[Option[Expr[TC[A]]]] = {
    val missing = typeArguments
      .foldLeft(List.empty[??]) { (distinct, argument) =>
        if (distinct.exists(_.Underlying =:= argument.Underlying)) distinct else distinct :+ argument
      }
      // not a type constructor (`List`, an abstract `F[_]`, a type lambda) nor a wildcard: it can have an instance
      .filter(_.Underlying.isProperType)
      .filter { argument =>
        import argument.Underlying as B
        implicit val DependencyT: Type[TC[B]] = typeClass[B]
        Expr.summoning[TC[B]].ignoring(ignored*).resolveAsOption.isEmpty
      }
    if (missing.isEmpty)
      Log.info(s"No user instance to complete for ${Type[A].prettyPrint}: all its type arguments have instances") >>
        MIO.pure(None)
    else {
      implicit val InstanceT: Type[TC[A]] = typeClass[A]
      val givens: List[??] = missing.map { argument =>
        import argument.Underlying as B
        typeClass[B].as_??
      }
      def notCompleted: MIO[Option[Expr[TC[A]]]] = Log.info(
        s"No user instance for ${Type[A].prettyPrint} could be completed with instances for " +
          missing.map(_.Underlying.prettyPrint).mkString(", ")
      ) >> MIO.pure(None)
      Expr.summoning[TC[A]].ignoring(ignored*).withGivens(givens*).resolve match {
        case Left(_) => notCompleted
        // (Scala 2) found without any of the givens: not a user instance that needs them
        case Right(found) if found.usedGivens.isEmpty => notCompleted
        case Right(found)                             =>
          val usedTypes = found.usedGivens.map(missing(_))
          Log.info(
            s"Completing the implicit ${Type[TC[A]].prettyPrint} with derived instances for " +
              usedTypes.map(_.Underlying.prettyPrint).mkString(", ")
          ) >>
            usedTypes
              .foldLeft(MIO.pure(Vector.empty[Expr_??])) { (previous, argument) =>
                import argument.Underlying as B
                implicit val DependencyT: Type[TC[B]] = typeClass[B]
                previous.flatMap(done => dependency[B].map(expr => done :+ expr.as_??))
              }
              .map(dependencies => Some(found.build(dependencies.toList)))
      }
    }
  }
}

object UserInstances {

  /** Thrown (via `MIO.fail`) when the implicit search of a user-provided instance failed because a candidate's macro
    * expansion crashed: deriving the type structurally instead would silently change the result.
    */
  final class CrashedImplicitSearch(typeName: String, reason: String)
      extends RuntimeException(
        s"The implicit search for $typeName failed because the macro expansion of a candidate crashed " +
          s"(the type is not derived instead, as that could silently change the result): $reason"
      )

  /** Thrown (via `MIO.fail`) when more than one user-provided instance matches: deriving the type structurally instead
    * would silently ignore all of them.
    */
  final class AmbiguousImplicitSearch(typeName: String, reason: String)
      extends RuntimeException(
        s"The implicit search for $typeName is ambiguous, so none of the instances in scope can be used (the type is " +
          s"not derived instead, as that would silently ignore them). Leave a single instance in scope: $reason"
      )

  // Scala 3 and Scala 2 (Hearth's `SummoningResult.isCandidateMacroFailure` looks for the same texts)
}
