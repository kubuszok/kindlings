# Hearth gaps met by cats-tagless-derivation's trait algebras

Found 2026-11-27 with Hearth `0.4.5-18-g99ac2ae-SNAPSHOT` (re-checked on 2026-11-28: item 2 fixed in `0.4.5-29-g7665242-SNAPSHOT`, the named-alias part of item 5 in `0.4.5-34-g86dfe7a-SNAPSHOT` (kubuszok/hearth#425); item 3 fixed in `0.4.5-41-g20a373a-SNAPSHOT` (kubuszok/hearth#430), items 1 and 4 still open, the Scala 2 type lambdas by design) (Scala 2.13.18, 3.8.3) while bringing `cats-tagless-derivation`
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

## 3. ~~Dependent method types in forwarded calls~~ (fixed in Hearth #430, snapshot `0.4.5-41-g20a373a-SNAPSHOT`)

`def dependent[A](f: DepFn[A])(out: f.Out): F[A => f.Out]` (cats-tagless' `autoApplyKTests.AlgWithDependentType`):
forwarding the override's `out` to the source method used to fail, because Hearth's expected type for `out` was `f.Out`
with the *source* method's `f` (Scala 3: "Found: f.Out, Required: f².Out"; Scala 2: "type mismatch; found: out.type
(with underlying type f.Out) required: f.Out"). kubuszok/hearth#430 resolves the expected parameter type against the
arguments passed for the earlier clause; `AlgWithDependentType` derives `ApplyK`, `FunctorK`, `SemigroupalK` and
`InvariantK` on both versions (`UpstreamParitySpec`).

## 4. Refined algebras (type members)

`AlgWithTypeMember[F] { type T = String }` (cats-tagless' `AlgWithTypeMember.Aux[F, String]`, `AlgWithTypeBound`,
`AlgWithAbstractTypeClass`): `KindlingsFunctorK.derived[[F[_]] =>> AlgWithTypeMember.Aux[F, String]]` fails on Scala 3
with "Expected `fun.tpe` to widen into a `MethodType`" (a compiler assertion while building a tree for the refined
type; with `-Xcheck-macros` the non-alias refinement reports "Malformed tree"), and on Scala 2 no rule applies
(`AnonymousInstance.parse` of the refined type). cats-tagless implements the refinement's type members in the
anonymous class (`delegateAbstractTypes` / `newTypeAlias`).

Wanted: `AnonymousInstance` of a refined type, implementing its type members (and the parent's abstract ones from the
source instance).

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
