# Hearth gaps met by cats-tagless-derivation's trait algebras

Found 2026-11-27 with Hearth `0.4.5-18-g99ac2ae-SNAPSHOT` (re-checked on 2026-11-28: item 2 fixed in `0.4.5-29-g7665242-SNAPSHOT`, the named-alias part of item 5 in `0.4.5-34-g86dfe7a-SNAPSHOT` (kubuszok/hearth#425); items 1 and 3 still open, item 4 fixed in `0.4.5-41-g8cc76ea-SNAPSHOT` (kubuszok/hearth#431) except two Scala 2 bugs, the Scala 2 type lambdas by design) (Scala 2.13.18, 3.8.3) while bringing `cats-tagless-derivation`
to parity with cats-tagless 0.16.6 (`docs/user-guide/feature-parity.md`, section cats-tagless-derivation). The visible
tests are `cats-tagless-derivation/src/test/scala/.../KnownGapsSpec.scala` (each asserts today's compile error, so a fix
in Hearth makes it fail and forces the docs update) and the fixtures in `UpstreamAlgebras.scala`.

## 1. No cross-platform type lambda construction (worked around)

cats-tagless looks up `FunctorK[[F[_]] =>> EitherT[F, E, A]]` (and `ContravariantK` / `InvariantK` / `SemigroupalK`)
for every member type that nests the algebra's `F`. Hearth can apply a type constructor (`UntypedType.applyTypeArgs`)
but cannot build `[F[_]] =>> T[F]` from `T[X]`. Kindlings applies the algebra to a marker constructor
(`CatsTaglessFactories.KProbe`) and replaces it with a lambda parameter in a per-version helper
(`TypeLambdaOverProbe`: `TypeLambda` + `substituteTypes` on Scala 3, `polyType` + `Type.map` on Scala 2).

Wanted: `UntypedType.lambdaOver(tpe: UntypedType, param: UntypedType): UntypedType` (or a `Type.CtorK1.abstractOver`).

## 2. ~~`Parameter.byNameUnderlying` is not substituted~~ (fixed in Hearth 0.4.5-29)

`byNameUnderlying` now has the class' and the method's type arguments applied; `AlgWithConstantReturnTypes.defer[A](x:
=> A)` derives on both versions (`UpstreamParitySpec`), and Kindlings' own unwrapping of the by-name type is gone.

## 3. Dependent method types in forwarded calls

`def dependent[A](f: DepFn[A])(out: f.Out): F[A => f.Out]` (cats-tagless' `autoApplyKTests.AlgWithDependentType`):
forwarding the override's `out` to the source method fails - Hearth's expected type for `out` is `f.Out` with the
*source* method's `f` (Scala 3: "Found: f.Out, Required: f².Out"; Scala 2: "type mismatch; found: out.type (with
underlying type f.Out) required: f.Out"). The expected parameter type should be resolved against the arguments passed
for the earlier clause.

**Still failing with Hearth `0.4.5-29-g7665242-SNAPSHOT` (re-run 2026-11-28).** Hearth-only reproducer:
`repro-details/dependent-method-types/` (`shared/ReproImpl.scala` builds `new A { override def m(...) = src.m(...) }`
with `AnonymousInstance` + `Method.fold`, as Kindlings does; `macro-2.13/`, `macro-3/`, `usage-2.13/`, `usage-3/`, build
command and full output in `output.txt`). Summary of `output.txt`:

- Scala 2.13: `OverrideContext.parameters` are now typed with the declared types (`out: f.Out`, conforms), but the
  forwarded call `src.dependent[A](f)(out)` does not type-check: `type mismatch; found: out.type (with underlying type
  f.Out) required: f.Out` - the expected type refers to the source method's `f`, also when the argument is cast.
- Scala 3: `Method.fold` returns `Left(Argument for parameter out of dependent has type out.type, expected f.Out)`; with
  the argument cast to the expected type the result fails with `ExprCastException` (`Expected type:
  List[Function1[A, f.Out]]`, `Actual type: List[Function1[A, f.Out]]` - two different `f`s).

## 4. ~~Refined algebras (type members)~~ (fixed in Hearth #431, snapshot `0.4.5-41-g8cc76ea-SNAPSHOT`)

`AlgWithTypeMember[F] { type T = String }` (cats-tagless' `AlgWithTypeMember.Aux[F, String]`, `AlgWithTypeBound`,
`AlgWithAbstractTypeClass`) used to fail on Scala 3 with "Expected `fun.tpe` to widen into a `MethodType`" and on Scala 2
with no applicable rule. kubuszok/hearth#431 makes `AnonymousInstance` emit the type members fixed by a refinement and
lets `construct` define the remaining abstract ones (`TypeMemberDefinition.SameAsIn(source)`: `type T = source.T`).
Kindlings passes `SameAsIn(af)` for the members a refinement leaves abstract, like cats-tagless' `delegateAbstractTypes`
(`RefinedAlgebrasSpec`, refined and plain algebras, all six type classes).

**Scala 2, still failing on `0.4.5-41-g8cc76ea-SNAPSHOT`** - Hearth-only reproducer:
`repro-details/type-member-alias-ctor/` (`macro-2.13/`, `usage-2.13/`, build command and output in `output.txt`):

- An algebra applied to an alias type constructor (Kindlings' erased `type WCtor2[A] = Any`) whose member mentions a
  type member: `new Alg[W] { type T = src.T; override def a: scala.Any[this.T] = ... }` - "Any does not take type
  parameters". `typeTreeInNewInstance` (`UntypedTypesScala2`) rebuilds `W[this.T]` from `tpe.typeConstructor`, which
  dealiases `W` to `Any`; dealiasing the alias application first (`W[this.T]` = `Any`) would avoid it. Breaks every
  type-member algebra (refined or plain) whose `F[T]` mentions `T`.
- `Method.totalParameters` of `def a[T: TC](t: T)`, where `TC` is an abstract type-constructor member, has empty clauses
  (`List(List(), List())`; `def b[T: Ordering](t: T)` lists `t` and the evidence). Kindlings then has no parameters to
  forward (plain `AlgWithAbstractTypeClass`; the refined `Aux[F, Show]` derives).

## 5. Algebras with extra type parameters

- **Named alias, explicit type argument:** `KindlingsFunctorK.derived[AlgWithExtraTPString]` (with
  `type AlgWithExtraTPString[F[_]] = AlgWithExtraTP[F, String]`) derives on Scala 2 and 3 since Hearth
  `0.4.5-34-g86dfe7a-SNAPSHOT` (`UpstreamParitySpec`).
- **Scala 2, type lambdas (permanent):** `KindlingsFunctorK.derived[AlgWithExtraTP[*[_], String]]` fails: a type lambda
  applied inside a cross-quote is not supported by Hearth, by design (documented in Hearth's cross-quotes guide).
  `KnownGapsSpec` keeps the case. The same lambda is what scalac infers for
  `val f: FunctorK[AlgWithExtraTPString] = KindlingsFunctorK.derived` (no explicit type argument), which then fails with
  `Any does not take type parameters` - only in a real compilation, so `compileErrors` cannot assert it.
- **Scala 3:** the type lambda `[F[_]] =>> AlgWithExtraTP[F, String]` and the alias from the expected type derive as
  well (`ExtraTypeParamsSpec`).
