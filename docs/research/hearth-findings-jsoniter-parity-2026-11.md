# Hearth findings from the jsoniter-scala parity work (2026-11)

Found while porting jsoniter-scala's own `JsonCodecMakerSpec` (v2.42.3) into the oracle suite
`JsoniterUpstreamSpecOracleSpec` (upstream-oracle-tests). Hearth `0.4.5-18-g99ac2ae-SNAPSHOT`, Scala 3.8.4 / 2.13.18.

The other findings of that batch (default values of a case class nested in a trait, a Java enum nested in a Java class,
Java enums read from a class file, `Enumeration` children that are not accessible, field names starting or ending with
a space and encoded names printed on Scala 2) were fixed in Hearth `0.4.5-29-g7665242-SNAPSHOT` and
`0.4.5-33-g3032eaa-SNAPSHOT`; their cases are back in the oracle suite (`nestedUser`, `nestedBox`, `nestedJavaEnumTop`,
`operators`).

## 1. The `Factory` summoned for an abstract collection type is the one of its element type's companion (Scala 2 + 3)

**Status:** NOT A HEARTH BUG - kept as a documented difference (maintainer decision). A plain
`implicitly[scala.collection.Factory[...]]` gives the same result on 2.13.18 and 3.8.4: it is Scala's implicit search.
Documented in `docs/user-guide/feature-parity.md` ("Collections typed as an abstract collection type"); visible as the
expected differences of `defaults / mutableIterables`, `defaults / mutableMaps` and the two "rebuilt as the declared
implementations" tests.

`IsCollectionProviderForScalaCollection` summons `scala.collection.Factory[Item, A]`. `Factory[-A, +C]` is covariant in
the collection, and the implicit scope of `Factory[Item, Coll[Item]]` includes the companion of `Item`. When `Item` is
itself a collection which is a subtype of `Coll[_]`, its companion's `iterableFactory` / `mapFactory`
(`Factory[X, Item[X]]`, with `X = Item`) is more specific than `Coll`'s own and wins:

```scala
implicitly[Factory[mutable.Stack[Float], mutable.IndexedSeq[mutable.Stack[Float]]]]
// builds a mutable.Stack[mutable.Stack[Float]], not mutable.IndexedSeq's default (ArrayBuffer)
implicitly[Factory[(Float, mutable.ListMap[BigInt, String]), mutable.Map[Float, mutable.ListMap[BigInt, String]]]]
// builds a mutable.ListMap (linear-time inserts), not a mutable.HashMap
```

So `mutable.Map[K, mutable.ListMap[..]]`, `Set[ListSet[A]]`, `collection.Seq[Vector[A]]`, `Iterable[Queue[A]]`, ... are
decoded into the element type's implementation. Besides the observable class, this is a performance trap when the
element type is a linear-time collection (`ListMap`, `ListSet`). jsoniter-scala builds the declared type's own default.

(A possible change, not planned: resolve the factory of the standard library's abstract collection types from the
collection type's own companion, `Coll.iterableFactory[Item]` / `mapFactory`, instead of the implicit search.)
