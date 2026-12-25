# Performance survey of generated code and macro expansion (2026-12)

A survey of the generated code (runtime) and of the macro expansion (compile time) listed six suspected problems,
found by reading the sources. Each was checked and measured before and after a change; only the changes that measured
as a win (or that fix something other than speed: tree depth, class count) were kept.

Machine: a shared Apple Silicon laptop (14 cores) running other agents' builds and benchmarks, load 3-28 during the
runs. Benchmarks: JMH on the pinned Temurin 25, `-f 2 -wi 5 -i 8`, with `-prof gc`; "before" and "after" built from
the same tree and run back to back (`git checkout` of the macro sources only), so that both sides see the same load.
Runs during load spikes were discarded (they show as ±20-40% errors and as "changes" in benchmarks of untouched code).

## Kept

### Scope names built on every expansion (compile time)

`Log.namedScope(name)` takes its name strictly (unlike `Log.info(message)`, which is by-name), so the text is built on
every expansion even with logging off. Encoders of circe, yaml, xml, sconfig, pureconfig, avro, ubjson and
fast-show-pretty printed the encoded value (`${ectx.value.prettyPrint}`, an `Expr`) per field and per enum case. They
now print the field name and the field's type (type prints are memoized per expansion).

Compile time of `circeDerivation/Test/compile` (test outputs deleted, a fresh probe file so the build cache cannot
restore them; server CPU seconds, runs with load below 11):

| | old names | new names |
|---|---|---|
| Scala 3 | 45.3, 52.9 | 47.3 |
| Scala 2.13 | 49.5, 48.7 | 51.5, 53.2, 44.7 |

The difference is below the noise of a shared machine (runs under load spikes took 67-89 s, and two timed out a
derivation): printing a tiny expression per field is cheap next to deriving the field. The change stays because the
work is useless, but it is not a measurable compile-time win at this scale.

### Statements nested per field (tree depth)

avro (record puts, schema fields), sconfig and pureconfig (object fields, tuple elements) and ubjson (object fields,
tuple elements, absent-field fills) folded their statements with `{ acc; s }`, nesting the tree once per field.
`FlatNameDispatch.statementsBlock` (derivation-commons) builds a balanced tree of blocks (depth `log2(n)`). The bytecode
does not change; the depth does (the same depth that made `::`-folds of ~100 fields exceed Scala 3.10's recursion
limit). jsoniter-derivation still has four such folds (`DecoderHandleAsCaseClassRule`, `EncoderHandleAsCaseClassRule`,
`EncoderHandleAsNamedTupleRule`, `EncoderHandleAsTupleRule`): left for after the jsoniter-scala 2.45 update.

### Anonymous `Factory` per collection splice (class count)

cats-integration's collection providers (NonEmptyList, NonEmptyVector, NonEmptySeq, NonEmptyLazyList, NonEmptyChain,
Chain, NonEmptyMap, NonEmptySet) spliced `new Factory[E, List[E]] { ... }` wherever a derivation needed their factory:
one class per use site. They now splice `IterableFactory.toFactory[E, List](List)`.

| integration-tests test classes | before | after |
|---|---|---|
| Scala 3: classes / anonymous classes | 273 / 54 | 224 / 5 |
| Scala 2.13: classes / anonymous classes | 200 / 51 | 151 / 2 |

(Measured after `integrationTests/clean`: without it zinc keeps the test classes expanded by the old macro, because
the providers' API did not change.)

### Size guards

New `*BytecodeSizeSpec`s derive their instances for a 100-field case class (cats-tagless: a 100-method algebra) and
fail when a method exceeds 8000 B (HotSpot's JIT limit) or the class files exceed a linear budget:

| 100 fields, Scala 3 (2.13) | class files | largest method |
|---|---|---|
| cats (Show, Eq, Order, Hash, Monoid) | 61.8 KB (55.5 KB) | 3473 B (2868 B), `compare` |
| diff | 128.8 KB (105.1 KB) | 7340 B (6439 B), `diff` |
| scalacheck (Arbitrary, Cogen, Shrink) | 28.2 KB (26.0 KB) | 1635 B (1612 B) |
| tapir-schema | 13.6 KB (13.5 KB) | 5352 B (5322 B), the schema initializer |
| cats-tagless (FunctorK, 100 methods) | 16.8 KB (17.6 KB) | 64 B |
| optics (3 `modify` paths) | 7.9 KB (8.2 KB) | 414 B |

diff is the one close to the limit: ~73 B per field in one method, so ~110 fields exceed 8000 B, and every field of
`diff` and `snapshot` passes the type's name as a thunk (a lambda method per field, ~1.3 KB of class per field). Not
changed here.

## Measured and not kept

### Collection encoders: a loop calling the item's def instead of a runtime helper with a `Function1`

circe, yaml, sconfig, pureconfig, ubjson and xml encode a collection with a runtime helper
(`encodeIterable(items, item => encode_Item(item, config))`); jsoniter and avro emit a loop. The loop
(`IsCollectionOf.foreach` calling the item's cached def, appending to a builder) was implemented for all six and
measured with `CollectionEncodeBenchmark` (50 `Address`es, 200 `Int`s, 100 `String`s; added by this survey):

| ops/s, before → after | ratio | B/op before → after |
|---|---|---|
| circe 266702 → 253756 | 0.95 | 38720 → 37480 |
| pureconfig 78245 → 76165 | 0.97 | 68840 → 69536 |
| sconfig 73584 → 70880 | 0.96 | 59632 → 61880 |
| ubjson 105656 → 102860 | 0.97 | 29368 → 34064 |
| xml 202174 → 178195 | 0.88 | 74192 → 82792 |
| yaml 33592 → 32033 | 0.95 | 163520 → 162512 |

No win anywhere: with one item type per call site the helper's lambda is monomorphic and the JIT inlines both, and the
per-collection closure is scalar-replaced. The output was byte-identical (ubjson, xml, sconfig, pureconfig, circe;
yaml's `SequenceNode` held a `Vector` instead of a `List`). Reverted. Decoders building collections already loop with
a builder; their size hint would come from the format's array, not from Hearth's `sizeHintForBuilder` (which measures a
source collection).

### ubjson decoder: typed locals instead of `Array[Any]`, no closures

The ubjson decoder of a case class with a config known at compile time and at most 8 keys collects values into an
`Array[Any]` (boxing primitives) through `UBJsonDerivationUtils.readObject(reader, n, construct)(dispatch)`, two
closures per decode, with a chain of `==` on the key. (The "erased `Function1` per field" is a lambda literal applied
in place: the compiler inlines it.) A rewrite with one typed local per field, presence bits in an `Int`, no array and no
closure:

| ops/s, before → after | ratio | B/op before → after |
|---|---|---|
| SimpleCC 11097362 → 8529724 | 0.77 | 440 → 384 |
| Person 1085716 → 1007987 | 0.93 | 3260 → 3000 |
| Event 1130995 → 890856 | 0.79 | 3520 → 3272 |

(With a `match` on the key - a `hashCode` switch - it was slower still: the key is a fresh `String` per field, whose
hash is computed each time.) Reverted. A JFR profile shows why the shape of the generated code hardly matters here:
half of the decode time is `ByteArrayInputStream.read()`, which `UBJsonReader` calls per byte, and which is
`synchronized`; the generated code is ~2%. When the whole decode is inlined into the benchmark the JIT can elide those
locks (the reader does not escape), which favours decoders made of tiny methods. **The next ubjson read win is in
`UBJsonReader`: read from the byte array directly instead of through a synchronized `InputStream`.**

## Other findings

- optics: `wide.modify(_.f50).setTo(7)` with `f50: Long` infers `A = Long | Int` and the macro returns a tree that
  `-Xcheck-macros` rejects ("Found: Long | Int, Required: Long") instead of a type error at the call site.
- The sbt build cache and zinc keep test classes expanded by an old macro whenever the macro's API does not change:
  always `module/clean` the modules whose tests expand a changed macro (also `benchmarks/clean` before benchmarking),
  as `AGENTS.md` says. Checking the bytecode of the test classes (a reference to a new runtime helper) is a quick way
  to see that a test run used the new expansion.
