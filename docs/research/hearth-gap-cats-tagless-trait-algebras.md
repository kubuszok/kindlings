# Hearth gaps met by cats-tagless-derivation's trait algebras

Found 2026-11-27 with Hearth `0.4.5-18-g99ac2ae-SNAPSHOT` (re-checked with `0.4.5-29-g7665242-SNAPSHOT` on 2026-11-28: item 2 fixed, items 1, 3, 4 and 5 still open) (Scala 2.13.18, 3.8.3) while bringing `cats-tagless-derivation`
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

## 4. Refined algebras (type members)

`AlgWithTypeMember[F] { type T = String }` (cats-tagless' `AlgWithTypeMember.Aux[F, String]`, `AlgWithTypeBound`,
`AlgWithAbstractTypeClass`): `KindlingsFunctorK.derived[[F[_]] =>> AlgWithTypeMember.Aux[F, String]]` fails on Scala 3
with "Expected `fun.tpe` to widen into a `MethodType`" (a compiler assertion while building a tree for the refined
type; with `-Xcheck-macros` the non-alias refinement reports "Malformed tree"), and on Scala 2 no rule applies
(`AnonymousInstance.parse` of the refined type). cats-tagless implements the refinement's type members in the
anonymous class (`delegateAbstractTypes` / `newTypeAlias`).

Wanted: `AnonymousInstance` of a refined type, implementing its type members (and the parent's abstract ones from the
source instance).

## 5. Scala 2: algebra type lambdas with extra type parameters

`KindlingsFunctorK.derived[AlgWithExtraTP[*[_], String]]` (or a `type L[F[_]] = AlgWithExtraTP[F, String]` alias)
fails on Scala 2.

**Hearth `0.4.5-29-g7665242-SNAPSHOT`: partly fixed, still failing.** Before, Scala 2 cross-quotes spliced the HKT type
parameter as its `typeSymbol` (the 2-parameter class: "AlgWithExtraTP takes 2 type parameters, expected: 1"). Now the
quote keeps the alias (`functorKInstance[UpstreamAlgebras.AlgWithExtraTPString]`), but typing the expansion fails with
`Any does not take type parameters`: the alias applied to the witness constructor inside the quote
(`(af: AlgWithExtraTPString[WCtor1]) => ...`, with `type WCtor1[A] = Any`) is not typed as the alias applied.
`AnonymousInstance` of `AlgWithExtraTPString[WCtor]` works. Hearth-only reproducer (re-run 2026-11-28):
`repro-details/scala2-hkt-alias-in-quote/` (`macro/Repro.scala`, `usage/Usage.scala`; build with
`scala-cli --power package macro --library -o macro.jar -f`, run with `scala-cli run usage --jar macro.jar --dep
com.kubuszok::hearth:0.4.5-29-g7665242-SNAPSHOT --repository https://central.sonatype.com/repository/maven-snapshots`):

```
[info] _root_.repro.Runtime.inst[usage.Aliases.AlgWithExtraTPString](((af: usage.Aliases.AlgWithExtraTPString[_root_.repro.W.WCtor]) => af))
[error] ./usage/Usage.scala:13:31
[error] Any does not take type parameters
```

(`repro.Repro.quoted[Plain]` for a plain `trait Plain[F[_]]` compiles.) Reported to the Hearth session on 2026-11-28.
On Scala 3 the type lambda `[F[_]] =>> AlgWithExtraTP[F, String]` works; a type alias for it fails like item 4.
