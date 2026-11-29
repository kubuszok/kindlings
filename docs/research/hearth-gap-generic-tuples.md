# Hearth gap: `CaseClass` does not decompose Scala 3 generic tuples

Status: **FIXED in Hearth #432** (kubuszok/hearth#432, snapshot `0.4.5-42-g047e18e-SNAPSHOT`); the Kindlings workaround
(`derivation-commons` `GenericTuples` and the copy in jsoniter-derivation's Scala 3 `CodecMacros`) is removed.

Found 2026-11-28 with Hearth `0.4.5-18-g99ac2ae-SNAPSHOT`, while adding tuples with more than 22 elements to
pureconfig-derivation and sconfig-derivation. Since Hearth `0.4.5-29-g7665242-SNAPSHOT` `CaseClass.parse` of a `*:`
chain or a 22+ tuple returned a clean `Left` (and tuples are never an `Enum`, also on Scala 3.8+, where `*:` is sealed).
Since Hearth #432 they are decomposed.

## What was wrong (before 0.4.5-29)

On Scala 3, `Type[A].isTuple` is `true` for every subtype of `Tuple` (`EmptyTuple`, `H *: T`, tuples with more than 22
elements, which Scala 3 represents as `*:` chains and builds as `TupleXXL` at runtime), but `CaseClass.parse[A]` only
worked for `TupleN` (`(A, B)`, `Tuple2[A, B]`). For `Int *: String *: EmptyTuple` or a 23-element tuple it did not
return `Left` with a reason: it returned a `CaseClass` of the abstract class `*:` whose use failed later with an
exception, `key not found: T2`.

## Reproducer

With the tuple rules of pureconfig-derivation as they were before generic tuple support (only `CaseClass.parse`):

```scala
type T23 = (Int, String, Int, String, Int, String, Int, String, Int, String, Int, String,
            Int, String, Int, String, Int, String, Int, String, Int, String, Boolean)
KindlingsConfigReader.derived[T23]                          // Macro derivation failed: key not found: T2
KindlingsConfigReader.derived[Int *: String *: EmptyTuple]  // Macro derivation failed: key not found: T2
```

## The fix in Hearth (#432)

On Scala 3 a `*:` chain ending in `EmptyTuple` or a `TupleN` (also `Int *: (String, Boolean)`, flattened, and every
tuple of more than 22 elements) is a `CaseClass`: a synthetic primary constructor with parameters `_1`..`_N` (`new
TupleN(...)` up to 22 elements, `Tuple.fromArray(Array[Object](...))` above) and synthetic case fields `_1`..`_N` read
with `productElement(i).asInstanceOf[Ei]`. `EmptyTuple` is a `SingletonValue`. `Type[A].isCaseClass` stays `false` for
generic tuples, which is how the modules tell them from `TupleN`.

## How Kindlings uses it

- pureconfig-derivation and sconfig-derivation tuple rules: `CaseClass.parse`; a `TupleN` (`isCaseClass`) is also read
  from its product representation (`{ _1 = ..., _2 = ... }`), a generic tuple only from a list (as upstream's Scala 3
  derivation). `EmptyTuple` (`SingletonValue`) is the empty list.
- jsoniter-derivation tuple rules: `CaseClass.parse`, `EmptyTuple` through `SingletonValue` (`[]`).
- Generated code: identical for `TupleN` and 23+ tuples; a `*:` chain of up to 22 elements is now built with `new
  TupleN(...)` instead of `Tuple.fromArray(Array[Object](...))` (one allocation less).

Covered by `GenericTupleSpec` (scala-3 test dirs of pureconfig-derivation and sconfig-derivation),
`JsoniterScala3ParitySpec` and `PureConfigScala3OracleSpec`.

## Remaining gap: a recursive type alias of a `TupleN`

`type R = (Int, Option[R])` is not a `CaseClass` (`Type[R].isCaseClass` is `false`: `dealias` does not unfold a
recursive alias, and Hearth's generic tuple unfolding only applies when the unfolded type is a `*:` chain).
jsoniter-derivation (the only module supporting it, `JsoniterScala3ParitySpec`) unfolds the alias itself
(`unfoldRecursiveAlias`, as it already did for recursive named tuples) and derives the tuple it stands for. Hearth could
treat a recursive alias of a `TupleN` as that `TupleN`'s `CaseClass`.
