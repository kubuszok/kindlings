package hearth.kindlings.derivation.compiletime

import hearth.MacroCommons

trait MethodFolds { this: MacroCommons =>

  /** Folds a method that should never require an instance (constructors, default-value accessors, companion `apply`s).
    *
    * `Method.fold` forces an `onInstance` branch that can only return an `Expr_??` — for instance-free methods the
    * branch is unreachable, and modules used to put `throw new RuntimeException(...)` there, which would crash the
    * compiler instead of reporting a derivation error. This helper goes through `foldF` with an `Either` so the
    * impossible case becomes a `Left` that callers route into the MIO error channel like any other failure.
    *
    * A constructor that is not accessible where the macro expands is a `Left` too (see
    * [[inaccessibleConstructorReason]]): the generated code would not compile, and a smart constructor is never
    * bypassed. Modules check this with a type-class-specific message before deriving; this is the safety net.
    */
  final def foldInstanceFree(method: Method, what: => String)(
      onTypes: Method.ApplyTypes => UntypedTypeArguments,
      onValues: Method.ApplyValues => Arguments
  ): Either[String, Expr_??] = {
    type EitherString[A] = Either[String, A]
    val inaccessible =
      if (method.asUntyped.isConstructor) inaccessibleConstructorReason(method, "type class instance", "") else None
    inaccessible.toLeft(()).flatMap { _ =>
      method
        .foldF[EitherString](
          onInstance = _ => Left(s"$what should not require an instance: ${method.prettyPrint}"),
          onTypes = at => Right(onTypes(at)),
          onValues = av => Right(onValues(av))
        )
        .flatten
    }
  }

  /** `None` if `constructor` can be called where the macro expands, otherwise the reason why a `typeClass` that builds
    * values through it cannot be derived.
    *
    * Decoders (and other type classes constructing values: readers, `Arbitrary`, `Monoid`...) call the primary
    * constructor directly, so they must check it is accessible at the call site first - otherwise the generated code
    * would fail with the compiler's raw access error, or (were access bypassed) skip a smart constructor guarding the
    * type's invariants. `AtCallSite` (not `Everywhere`) keeps `private[pkg]` constructors and derivations written
    * inside the companion object working.
    *
    * @param constructor
    *   the constructor the derivation would call (usually `caseClass.primaryConstructor`)
    * @param typeClass
    *   the name of the derived type class, as the user knows it (e.g. `Decoder`, `ConfigReader`, `Arbitrary`)
    * @param instanceExample
    *   an example of a hand-written instance built from a smart constructor (e.g. `Decoder[String].emap(...)`), or
    *   empty
    */
  final def inaccessibleConstructorReason(
      constructor: Method,
      typeClass: String,
      instanceExample: String
  ): Option[String] =
    if (constructor.isAvailable(AtCallSite)) None
    else {
      val example = if (instanceExample.isEmpty) "" else s" ($instanceExample)"
      val article = if (typeClass.headOption.exists("AEIOaeio".contains(_))) "an" else "a"
      Some(
        s"its primary constructor is not accessible here, so $article $typeClass cannot be derived without bypassing it " +
          "(e.g. a smart constructor). Derive it where the constructor is accessible (e.g. in the companion object) " +
          s"or provide an instance built from the companion's smart constructor$example"
      )
    }
}
