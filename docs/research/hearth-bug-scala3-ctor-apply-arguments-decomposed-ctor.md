# Hearth bug: on Scala 3, `Type.Ctor.applyArguments` rejects a type constructor read by `Type.decompose2`

**Status:** FIXED in Hearth `0.4.7-85-g8665ff29-SNAPSHOT` (57bdc61b, "Type.Ctor.applyArguments accepts an unapplied
class as a type constructor argument"); `summonBi2` now uses `BiTypeClassCtor` too. Found on 2026-12-24 with Hearth `0.4.7-41-gf5ae3e2a-SNAPSHOT` (the 0.4.8 candidate with user-defined
type constructors), Scala 3.8.4. Scala 2.13 is not affected.

## Symptom

cats-derivation applies `cats.Bifunctor` / `Bifoldable` / `Bitraverse` (kind `(* -> * -> *) -> *`) to binary type
constructors with a user-defined constructor (`ErasedBiSupport.BiTypeClassCtor`, `@GenerateCtor`). Its `apply` works
for a constructor from `Type.Ctor2.of[F]` (an `HKTypeLambda`), but for the constructor of a field type read with
`Type.decompose2` (a bare class `TypeRef`, e.g. `scala.util.Either`) it fails the expansion:

```
Type.Ctor.applyArguments: the type argument 1 of cats.Bifunctor (scala.util.Either) should take 2 type parameter(s), but it takes 0
```

`UntypedType.applyTypeArgs` and `Type.Ctor2.fromUntyped(ctor).apply[Int, String]` accept the same constructor.

## Reproducer (Hearth only)

A user-defined `BiCtor[TC[_[_, _]]]` with `apply` written with `Type.Ctor.applyArguments`, applied to
`Type.Ctor2.fromUntyped(Type.decompose2[Either[Int, String]].get._1.asUntyped)`. The scala-cli project:
`hearth-repros/downstream-0.4.8/kindlings/ctor-apply-decompose2-nested-class` (next to this repository's checkout).

## Workaround

`ErasedBiSupport.summonBi2` (whose constructors come from `decompose2`) keeps `UntypedType.applyTypeArgs`; the entry
points (`deriveBifunctor` and the others, whose `F` comes from `Type.Ctor2.of[F]`) use `BiTypeClassCtor`.
