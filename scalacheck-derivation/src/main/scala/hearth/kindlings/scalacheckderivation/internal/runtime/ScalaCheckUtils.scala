package hearth.kindlings.scalacheckderivation.internal.runtime

import org.scalacheck.{Arbitrary, Cogen, Gen}
import org.scalacheck.rng.Seed

object ScalaCheckUtils {

  /** Generates a collection through the provider's smart constructor (`build`), so that the result has the requested
    * container type even when its intermediate `CtorResult` differs (e.g. `List` for `cats.data.NonEmptyList`).
    *
    * `build` may reject a candidate (e.g. an empty list for a non-empty container). Instead of throwing, a rejected
    * candidate is regenerated once with at least one element, and if that is rejected too the generator fails with
    * ScalaCheck's own `Gen.fail` - no value, which `forAll` counts as discarded, never an exception. An exception
    * thrown by the collection's builder itself (e.g. a negative element for `BitSet`) is treated as a rejection too.
    *
    * The size budget is halved for element generation to prevent infinite recursion on types like `List[TreeNode]`.
    * `elemGen` is by-name for the same reason: for a recursive type it is a call to the cached generator being defined.
    */
  def genCollection[Item, A](elemGen: => Gen[Item], build: List[Item] => Either[Any, A]): Gen[A] =
    Gen.sized { n =>
      val size = scala.math.max(n / 2, 0)
      Gen.resize(size, Gen.listOf(elemGen)).flatMap { items =>
        safeBuild(build, items) match {
          case Right(value) => Gen.const(value)
          case Left(_)      =>
            Gen.resize(size, Gen.nonEmptyListOf(elemGen)).flatMap { nonEmptyItems =>
              safeBuild(build, nonEmptyItems) match {
                case Right(value) => Gen.const(value)
                case Left(_)      => Gen.fail[A]
              }
            }
        }
      }
    }

  /** Like [[genCollection]], but with ScalaCheck's own sizing (`Gen.buildableOf`: up to `size` elements), for elements
    * that cannot contain the collection again: a standard collection gets exactly the values `Arbitrary.arbContainer`
    * generates for the same seed.
    */
  def genContainer[Item, A](elemGen: Gen[Item], build: List[Item] => Either[Any, A]): Gen[A] =
    Gen.listOf(elemGen).flatMap { items =>
      safeBuild(build, items) match {
        case Right(value) => Gen.const(value)
        case Left(_)      =>
          Gen.nonEmptyListOf(elemGen).flatMap { nonEmptyItems =>
            safeBuild(build, nonEmptyItems) match {
              case Right(value) => Gen.const(value)
              case Left(_)      => Gen.fail[A]
            }
          }
      }
    }

  /** `Gen.const(value)` for a singleton (case object, enum case, `Enumeration` value), typed as the singleton's type: a
    * Scala 2 `Enumeration` value `Mon` is typed `Value`, not `Mon.type`.
    */
  def constSingleton[A](value: Any): Gen[A] = Gen.const(value.asInstanceOf[A])

  /** `Gen.oneOf(first, second, rest*)`, for the subtypes of a sealed trait / enum. No longer called by the generated
    * code (kept for binary compatibility).
    */
  def oneOfGens[A](first: Gen[A], second: Gen[A], rest: List[Gen[A]]): Gen[A] = Gen.oneOf(first, second, rest*)

  /** How many candidates [[genValueType]] generates before giving up. */
  final val MaxValueTypeCandidates = 100

  /** Generates a value type through its smart constructor (`wrap`, e.g. a refined type's `refineV`): a rejected
    * candidate (a `Left`, or an exception thrown by `wrap`) is regenerated, up to [[MaxValueTypeCandidates]] times, and
    * then the generator fails with ScalaCheck's own `Gen.fail` - no value, which `forAll` counts as discarded, never an
    * exception.
    */
  def genValueType[Inner, A](innerGen: Gen[Inner], wrap: Inner => Either[Any, A]): Gen[A] = {
    def attempt(remaining: Int): Gen[A] = innerGen.flatMap { inner =>
      val wrapped =
        try wrap(inner)
        catch { case scala.util.control.NonFatal(e) => Left(e) }
      wrapped match {
        case Right(value)             => Gen.const(value)
        case Left(_) if remaining > 1 => attempt(remaining - 1)
        case Left(_)                  => Gen.fail[A]
      }
    }
    attempt(MaxValueTypeCandidates)
  }

  /** Generates a `FunctionN` like ScalaCheck's `Gen.functionN`: every generated function is pure - it perturbs a
    * generated seed with its arguments (through their `Cogen`s) and runs `resultGen` with the resulting seed. The
    * instances are by-name (and memoized) so that recursive types are not evaluated while their generator is built.
    */
  def genFunction[F](arity: Int, argCogens: => List[Cogen[Any]], resultGen: => Gen[Any]): Gen[F] = {
    lazy val cogens = argCogens.toArray
    lazy val gen = resultGen
    Gen.parameterized { params =>
      Arbitrary.arbLong.arbitrary.map { long =>
        val seed0 = Seed(long)
        FunctionArity
          .fromArray(
            arity,
            { args =>
              var seed = seed0
              var i = 0
              while (i < args.length) {
                seed = cogens(i).perturb(seed, args(i))
                i += 1
              }
              gen.pureApply(params, seed)
            }
          )
          .asInstanceOf[F]
      }
    }
  }

  /** Generates a `PartialFunction` like ScalaCheck's `arbPartialFunction`: an `A => Option[B]` function, unlifted. */
  def genPartialFunction[A, B](argCogen: => Cogen[A], resultGen: => Gen[Option[B]]): Gen[PartialFunction[A, B]] =
    genFunction[A => Option[B]](1, List(argCogen.asInstanceOf[Cogen[Any]]), resultGen.asInstanceOf[Gen[Any]])
      .map(Function.unlift(_))

  /** Generates a `Future` like ScalaCheck's `arbFuture`: either successful with a generated value or failed. */
  def genFuture[T](gen: => Gen[T]): Gen[scala.concurrent.Future[T]] =
    Gen.oneOf(
      Gen.lzy(gen).map(scala.concurrent.Future.successful(_)),
      Arbitrary.arbThrowable.arbitrary.map(scala.concurrent.Future.failed[T](_))
    )

  /** Generates a `Gen` like ScalaCheck's `arbGen`: mostly constant generators, sometimes a failing one. */
  def genGen[T](gen: => Gen[T]): Gen[Gen[T]] =
    Gen.frequency(5 -> Gen.lzy(gen).map(Gen.const(_)), 1 -> Gen.const(Gen.fail[T]))

  /** Runs a provider's build step, treating an exception thrown by the collection's own builder (e.g. a negative
    * element for `BitSet`) as a rejected candidate, like a `Left` from a smart constructor.
    */
  def safeBuild[Item, A](build: List[Item] => Either[Any, A], items: List[Item]): Either[Any, A] =
    try build(items)
    catch { case scala.util.control.NonFatal(e) => Left(e) }

  /** Combines a list of generators using flatMap chaining.
    *
    * This avoids relying on ScalaCheck's Buildable typeclass which has inconsistent behavior across ScalaCheck
    * versions. Instead, we manually chain generators with flatMap and construct the result from a List[Any].
    *
    * The implementation accumulates generated values in reverse order (for efficient prepend), then reverses the list
    * before passing it to the constructor.
    *
    * @param gens
    *   List of generators for each field (cast to Gen[Any] to work around path-dependent types)
    * @param construct
    *   Function that builds the final value from List[Any] (typically a case class constructor with casts)
    * @tparam A
    *   The type of value to construct
    * @return
    *   A generator that sequences all field generators and constructs the result
    */
  def sequenceGens[A](gens: List[Gen[Any]])(construct: List[Any] => A): Gen[A] = {
    def loop(remaining: List[Gen[Any]], acc: List[Any]): Gen[A] = remaining match {
      case Nil         => Gen.const(construct(acc.reverse))
      case gen :: tail => gen.flatMap(value => loop(tail, value :: acc))
    }
    loop(gens, Nil)
  }

  /** Like [[sequenceGens]], but hands the generated values to `construct` as an array (indexed in constant time; a
    * `List` read by index made constructing a wide case class quadratic in its number of fields).
    */
  def sequenceGensToArray[A](gens: List[Gen[Any]], size: Int)(construct: Array[Any] => A): Gen[A] = {
    def loop(remaining: List[Gen[Any]], acc: List[Any]): Gen[A] = remaining match {
      case Nil =>
        Gen.const {
          val values = new Array[Any](size)
          var i = size - 1
          var rest = acc
          while (i >= 0) {
            values(i) = rest.head
            rest = rest.tail
            i -= 1
          }
          construct(values)
        }
      case gen :: tail => gen.flatMap(value => loop(tail, value :: acc))
    }
    loop(gens, Nil)
  }

  /** Runtime type cast helper to avoid path-dependent type leakage in macros.
    *
    * The gen parameter is unused at runtime due to JVM type erasure, but carries type information at compile-time. This
    * allows `unsafeCast[A]` to infer A from `Gen[A]` without leaking path-dependent types like `param.tpe.FieldType`
    * into the generated code, which would cause "not found: value param" compilation errors.
    *
    * ==Type Witness Pattern==
    *
    * During macro expansion, we:
    *   1. Derive `Expr[Gen[FieldType]]` for each field (where FieldType is a path-dependent type)
    *   2. Create accessor functions that close over the typed generator expression
    *   3. Inside the accessor, call `unsafeCast(listValue, genExpr)` where genExpr is the type witness
    *   4. The compiler infers A = FieldType from Gen[FieldType], without the path dependency leaking
    *
    * Example generated code:
    * {{{
    * ScalaCheckUtils.unsafeCast(
    *   values(0),
    *   Arbitrary.arbString.arbitrary  // Type witness: Gen[String]
    * )
    * }}}
    *
    * At runtime, this is just `values(0).asInstanceOf[String]` due to type erasure.
    *
    * @param value
    *   The value to cast (typically extracted from a List[Any])
    * @param gen
    *   Type witness carrying the target type A (unused at runtime)
    * @tparam A
    *   The target type to cast to
    * @return
    *   value cast to type A
    */
  @scala.annotation.nowarn("msg=unused")
  def unsafeCast[A](value: Any, gen: Gen[A]): A = value.asInstanceOf[A]

  /** Runtime type cast helper using Shrink as type witness. Same pattern as unsafeCast but for Shrink derivation. */
  @scala.annotation.nowarn("msg=unused")
  def unsafeCastViaShrink[A](value: Any, shrink: org.scalacheck.Shrink[A]): A = value.asInstanceOf[A]
}
