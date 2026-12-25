# Hearth gaps met by cats-tagless-derivation's trait algebras

Found 2026-11-27 with Hearth `0.4.5-18-g99ac2ae-SNAPSHOT` (re-checked on 2026-11-28: item 2 fixed in `0.4.5-29-g7665242-SNAPSHOT`, the named-alias part of item 5 in `0.4.5-34-g86dfe7a-SNAPSHOT` (kubuszok/hearth#425); items 1 and 3 fixed in `0.4.5-62-g82705b6-SNAPSHOT` (kubuszok/hearth#436, #430), item 4 in kubuszok/hearth#437 with #439 (Scala 2 names of refined types), the Scala 2 type lambdas work with `0.4.7-85-g8665ff29-SNAPSHOT`) (Scala 2.13.18, 3.8.3) while bringing `cats-tagless-derivation`
to parity with cats-tagless 0.16.6 (`docs/user-guide/feature-parity.md`, section cats-tagless-derivation). All items are
fixed; the fixtures are in `UpstreamAlgebras.scala`.

## 1. ~~No cross-platform type lambda construction~~ (fixed in Hearth #433, snapshot `0.4.5-62-g82705b6-SNAPSHOT`)

cats-tagless looks up `FunctorK[[F[_]] =>> EitherT[F, E, A]]` (and `ContravariantK` / `InvariantK` / `SemigroupalK`)
for every member type that nests the algebra's `F`. Kindlings applies the algebra to a marker constructor
(`CatsTaglessFactories.KProbe`) and abstracts over it. This used to be a per-version helper (`TypeLambdaOverProbe`:
`TypeLambda` + `substituteTypes` on Scala 3, `polyType` + `Type.map` on Scala 2); since kubuszok/hearth#436 it is the
shared `UntypedType.lambdaOver(body, List(Type.Ctor1.of[KProbe].asUntyped))` (`TraitAlgebraBodies.lambdaOverProbe`).

## 2. ~~`Parameter.byNameUnderlying` is not substituted~~ (fixed in Hearth 0.4.5-29)

`byNameUnderlying` now has the class' and the method's type arguments applied; `AlgWithConstantReturnTypes.defer[A](x:
=> A)` derives on both versions (`UpstreamParitySpec`), and Kindlings' own unwrapping of the by-name type is gone.

## 3. ~~Dependent method types in forwarded calls~~ (fixed in Hearth #430, snapshot `0.4.5-62-g82705b6-SNAPSHOT`)

`def dependent[A](f: DepFn[A])(out: f.Out): F[A => f.Out]` (cats-tagless' `autoApplyKTests.AlgWithDependentType`):
forwarding the override's `out` to the source method used to fail, because Hearth's expected type for `out` was `f.Out`
with the *source* method's `f` (Scala 3: "Found: f.Out, Required: f².Out"; Scala 2: "type mismatch; found: out.type
(with underlying type f.Out) required: f.Out"). kubuszok/hearth#430 resolves the expected parameter type against the
arguments passed for the earlier clause; `AlgWithDependentType` derives `ApplyK`, `FunctorK`, `SemigroupalK` and
`InvariantK` on both versions (`UpstreamParitySpec`).

## 4. ~~Refined algebras (type members)~~ (fixed in Hearth #437, the rebased #431, with #439)

`AlgWithTypeMember[F] { type T = String }` (cats-tagless' `AlgWithTypeMember.Aux[F, String]`, `AlgWithTypeBound`,
`AlgWithAbstractTypeClass`) used to fail on Scala 3 with "Expected `fun.tpe` to widen into a `MethodType`" and on Scala 2
with no applicable rule. kubuszok/hearth#431 makes `AnonymousInstance` emit the type members fixed by a refinement and
lets `construct` define the remaining abstract ones (`TypeMemberDefinition.SameAsIn(source)`: `type T = source.T`).
Kindlings passes `SameAsIn(af)` for the members a refinement leaves abstract, like cats-tagless' `delegateAbstractTypes`
(`RefinedAlgebrasSpec`, refined and plain algebras, all six type classes).

**Scala 2** needed three more Hearth fixes, all in #437 / #439 (Hearth-only reproducer of the first two:
`repro-details/type-member-alias-ctor/`): an alias type constructor (Kindlings' erased `type WCtor2[A] = Any`) was
rebuilt as `Any[this.T]` in the override's signature; `def a[T: TC](t: T)` with an abstract type-constructor member
`TC` had empty parameter clauses, and then an existential skolem (`_1.TC[T]`) in its parameter types; and
`Type.shortName` of a refined type was `<refinement>` (Instrument's `algebraName`).

## 5. Algebras with extra type parameters

- **Named alias, explicit type argument:** `KindlingsFunctorK.derived[AlgWithExtraTPString]` (with
  `type AlgWithExtraTPString[F[_]] = AlgWithExtraTP[F, String]`) derives on Scala 2 and 3 since Hearth
  `0.4.5-34-g86dfe7a-SNAPSHOT` (`UpstreamParitySpec`).
- **~~Scala 2, type lambdas~~ (works with Hearth `0.4.7-85-g8665ff29-SNAPSHOT`):**
  `KindlingsFunctorK.derived[AlgWithExtraTP[*[_], String]]` and `val f: FunctorK[AlgWithExtraTPString] =
  KindlingsFunctorK.derived` (no explicit type argument, scalac infers the type lambda) derive in a real compilation
  (`src/test/scala-2/.../KindProjectorAlgebraSpec`). The former `KnownGapsSpec` asserted a compile error with
  `compileErrors`, where the kind-projector plugin does not run - so it failed for a different reason.
- **Scala 3:** the type lambda `[F[_]] =>> AlgWithExtraTP[F, String]` and the alias from the expected type derive as
  well (`ExtraTypeParamsSpec`).
