package hearth.kindlings.scalacheckderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.data.NonEmptyList
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import org.scalacheck.Gen

trait ArbitraryHandleAsEnumRuleImpl { this: ArbitraryMacrosImpl & MacroCommons & StdExtensions =>

  object ArbitraryHandleAsEnumRule extends ArbitraryDerivationRule("handle as enum when possible") {
    def apply[A: ArbitraryCtx]: MIO[Rule.Applicability[Expr[Gen[A]]]] =
      Enum.parse[A].toEither match {
        case Right(enumData) =>
          Log.info(s"Handling ${Type[A].prettyPrint} as enum") >>
            deriveEnumArbitrary[A](enumData).map(Rule.matched(_))
        case Left(reason) =>
          MIO.pure(Rule.yielded(reason))
      }

    @scala.annotation.nowarn("msg=is never used")
    private def deriveEnumArbitrary[A: ArbitraryCtx](enumData: Enum[A]): MIO[Expr[Gen[A]]] = {
      implicit val GenA: Type[Gen[A]] = ArbitraryTypes.Gen[A]

      // The children, with nested sealed traits flattened into their subtypes (each subtype once, even when reachable
      // through several sealed traits), like scalacheck-derived: every leaf has the same chance, and the size goes down
      // once per sealed hierarchy, not once per nesting level.
      // (the members of a union type are types of their own, e.g. `Option[String] | List[Int]`: never flattened)
      val childrenList =
        if (Type.isUnionType[A]) directSubtypesOf(enumData)
        else subtypesOf(enumCasesOf(enumData).expandWhere(isFlattened(_)))

      childrenList match {
        case Nil =>
          val err = ArbitraryDerivationError.EnumHasNoCases(Type[A].prettyPrint)
          Log.error(err.message) >> MIO.fail(err)
        case child :: children =>
          // Derive Gen for each enum case
          NonEmptyList(child, children)
            .parTraverse { case (_, enumChild) =>
              import enumChild.Underlying as CaseType
              Log.namedScope(s"Deriving Arbitrary for enum case ${CaseType.prettyPrint}") {
                deriveArbitraryRecursively[CaseType](using arbctx.nest[CaseType]).map { caseGen =>
                  Expr.quote(Expr.splice(caseGen).asInstanceOf[org.scalacheck.Gen[A]])
                }
              }
            }
            .map { caseGens =>
              val oneOfExpr = oneOf[A](caseGens.toList)
              // At size 0 only the cases that cannot reach `A` again are generated, so recursive types terminate
              // without a `Recursive`/`RecursionFallback` marker (when every case recurses, all of them are used).
              val nonRecursive = caseGens.toList.zip(childrenList).collect {
                case (gen, (_, child)) if !mentionsType(child.Underlying.as_??, Type[A].as_??, Set.empty, 0) => gen
              }
              val atZeroExpr =
                if (nonRecursive.isEmpty || nonRecursive.size == caseGens.toList.size) oneOfExpr
                else oneOf[A](nonRecursive)
              // `Either` and `Try` that cannot contain themselves: exactly ScalaCheck's `arbEither`/`arbTry` (what both
              // upstream derivations use), and union types: scalacheck-derived-extras' `arbUnion` - both pick a case
              // without touching the size.
              // (`Try`'s subtypes are `Failure`, `Success` by name and by declaration, ScalaCheck picks `Success` first.)
              if ((isEitherOrTry[A] || Type.isUnionType[A]) && nonRecursive.size == caseGens.toList.size)
                if (isTry[A]) oneOf[A](caseGens.toList.reverse) else oneOfExpr
              else
                Expr.quote {
                  _root_.org.scalacheck.Gen.sized { n =>
                    if (n <= 0) Expr.splice(atZeroExpr)
                    else _root_.org.scalacheck.Gen.resize(n - 1, Expr.splice(oneOfExpr))
                  }
                }
            }
      }
    }

    /** Whether the subtypes of a nested sealed type are generated as if they were direct ones: it has no `Arbitrary` of
      * its own in scope, and it is not a type with a dedicated rule.
      */
    private def isFlattened(nested: ??<:[?]): Boolean = {
      import nested.Underlying as C
      def hasDedicatedRule = CaseClass.parse[C].toOption.isDefined || (Type[C] match {
        case IsOption(_) | IsCollection(_) | IsMap(_) => true
        case _                                        => false
      })
      def hasUserInstance =
        ArbitraryTypes.Arbitrary[C].summonExprIgnoring(ArbitraryUseImplicitRule.ignoredImplicits*).toOption.isDefined
      !Type.isUnionType[C] && !hasDedicatedRule && !hasUserInstance
    }

    private def isTry[A: Type]: Boolean = {
      implicit val TryType: Type[scala.util.Try[Any]] = Type.of[scala.util.Try[Any]]
      Type.isSubtypeOf[A, scala.util.Try[Any]]
    }

    private def isEitherOrTry[A: Type]: Boolean = {
      implicit val EitherType: Type[Either[Any, Any]] = Type.of[Either[Any, Any]]
      Type.isSubtypeOf[A, Either[Any, Any]] || isTry[A]
    }

    private def oneOf[A: Type](gens: List[Expr[Gen[A]]]): Expr[Gen[A]] = {
      implicit val GenA: Type[Gen[A]] = ArbitraryTypes.Gen[A]
      gens match {
        case Nil                    => Expr.quote(_root_.org.scalacheck.Gen.fail[A])
        case single :: Nil          => single
        case first :: second :: Nil =>
          Expr.quote(_root_.org.scalacheck.Gen.oneOf(Expr.splice(first), Expr.splice(second)))
        case first :: second :: rest =>
          val restGens: Expr[_root_.scala.List[_root_.org.scalacheck.Gen[A]]] =
            listOf[_root_.org.scalacheck.Gen[A]](rest)
          Expr.quote {
            _root_.org.scalacheck.Gen.oneOf(Expr.splice(first), Expr.splice(second), Expr.splice(restGens)*)
          }
      }
    }
  }
}
