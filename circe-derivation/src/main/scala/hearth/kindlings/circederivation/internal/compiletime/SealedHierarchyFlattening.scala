package hearth.kindlings.circederivation.internal.compiletime

import hearth.MacroCommons
import hearth.kindlings.derivation.compiletime.EnumCasesSupport

/** Flattens nested sealed hierarchies the way circe's `ConfiguredEncoder`/`ConfiguredDecoder` do: a child of a sum that
  * is itself a derived sum contributes its own children (recursively), so `Child` of
  * `sealed trait GrandParent; sealed trait Parent extends GrandParent; case class Child(..) extends Parent` is encoded
  * as `{"Child":{..}}` (or with the discriminator `"Child"`) instead of `{"Parent":{"Child":{..}}}`.
  *
  * An intermediate sum with a user-provided instance is kept as a single entry named after the intermediate type, and
  * that instance is used for it (upstream keeps such an instance under its constructor name).
  */
trait SealedHierarchyFlattening extends EnumCasesSupport { this: MacroCommons =>

  /** Nested sums are flattened for sealed traits/classes and Scala 3 enums, not for Enumerations, Java enums or union
    * types.
    */
  protected def flattensNestedSums[A: Type]: Boolean =
    !Type[A].isEnumeration && !Type[A].isJavaEnum && !Type.isUnionType[A]

  /** How a value of a sum `A` is split into the subtypes it is dispatched on: nested derived sums are expanded, those
    * with a user-provided instance (as reported by `hasUserInstance`) are kept as one subtype.
    */
  protected def flattenedCases[A: Type](enumm: Enum[A])(hasUserInstance: ?? => Boolean): Enum.Cases[A] =
    if (flattensNestedSums[A])
      enumCasesOf(enumm).expandWhere(nested => !hasUserInstance(nested.Underlying.as_??))
    else directCasesOf(enumm)

  /** The subtypes in [[flattenedCases]], in the build-independent order. */
  protected def flattenedChildren[A: Type](enumm: Enum[A])(hasUserInstance: ?? => Boolean): List[(String, ??)] =
    (if (flattensNestedSums[A]) subtypesOf(flattenedCases[A](enumm)(hasUserInstance))
     else directSubtypesOf(enumm)).map { case (name, child) => (name, child.Underlying.as_??) }

  /** A sum type whose derived instances are marked as `KindlingsSumEncoder`/`KindlingsSumDecoder` (so that they are
    * flattened when used as the instance of an intermediate sealed trait). Options and collections are excluded.
    */
  protected def isMarkedSum[A: Type]: Boolean =
    flattensNestedSums[A] && SingletonValue.unapply(Type[A]).isEmpty && Enum.parse[A].toOption.isDefined &&
      !(Type[A] <:< Type.of[Option[Any]]) &&
      !(Type[A] <:< Type.of[Iterable[Any]])

  /** The names of the direct subtypes of `A` (circe's `constructorNames`, untransformed). */
  protected def directChildNames[A: Type](enumm: Enum[A]): List[String] =
    (if (flattensNestedSums[A]) subtypesOf(enumCasesOf(enumm)) else directSubtypesOf(enumm)).map(_._1)

  /** Upstream circe does not derive codecs for case classes with several parameter lists (its `Mirror`/`Generic` only
    * cover the first one), and encoding all of them while decoding only some would not round-trip: reject them.
    */
  protected def rejectMultipleParameterLists[A: Type](caseClass: CaseClass[A], macroName: String): Option[String] =
    if (SingletonValue.unapply(Type[A]).isDefined) None
    else if (caseClass.primaryConstructor.totalParameters.drop(1).exists(_.nonEmpty))
      Some(
        s"$macroName: ${Type[A].prettyPrint} has multiple parameter lists, which circe derivation does not support. " +
          "Move all fields into the first parameter list or provide an instance manually."
      )
    else None

  /** An `AnyVal` case class: unwrapped to its field by default, coded as a product (like upstream circe) when
    * `unwrapValueClasses` is disabled. Other value types (opaque types, refined/newtype integrations) are always
    * unwrapped.
    */
  protected def anyValCaseClass[A: Type]: Option[CaseClass[A]] =
    if (Type[A] <:< Type.of[AnyVal] && !Type[A].isPrimitive && !Type[A].isNamedTuple)
      CaseClass.parse[A].toOption.filter(_ => SingletonValue.unapply(Type[A]).isEmpty)
    else None

  /** Evaluates the configuration at compile time when possible (`Some` enables the compile-time checks and the
    * optimized codegen). `semiEval` follows immutable local `val`s on Scala 3 (including the proxies Scala 3 creates
    * for the non-inline arguments of inline methods, like `derived[A](using Configuration.default.withX)`) and refuses
    * `var`s and members of the module being compiled. Overridden on Scala 3 (`SemiEvalConfigPlatform`) to also follow
    * lazy local vals (a local `given Configuration`).
    */
  protected def semiEvalConfig(
      configExpr: Expr[hearth.kindlings.circederivation.Configuration]
  ): Option[hearth.kindlings.circederivation.Configuration] =
    configExpr.semiEval.toOption

  /** The configuration evaluated at compile time (when `semiEval` can), set by every entry point. */
  protected var evaluatedConfigFlags: Option[hearth.kindlings.circederivation.Configuration] = None

  /** The single field of a case class, for the explicit unwrapping API (generic-extras' `deriveUnwrapped*`). */
  protected def singleFieldCaseClass[A: Type](macroName: String): (CaseClass[A], Parameter) =
    CaseClass.parse[A].toOption.filterNot(_ => Type[A].isTuple || SingletonValue.unapply(Type[A]).isDefined) match {
      case Some(cc) =>
        cc.primaryConstructor.totalParameters.flatten.toList match {
          case (_, param) :: Nil => (cc, param)
          case other             =>
            Environment.reportErrorAndAbort(
              s"$macroName: ${Type[A].prettyPrint} must be a case class with exactly one field, it has ${other.size}."
            )
        }
      case None =>
        Environment.reportErrorAndAbort(
          s"$macroName: ${Type[A].prettyPrint} is not a case class with exactly one field."
        )
    }
}
