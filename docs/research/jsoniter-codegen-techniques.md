# jsoniter-scala Codegen Techniques Analysis

Analysis of `/tmp/jsoniter-scala/.../macros/JsonCodecMaker.scala` (Scala 3, 3472 lines).

## Key Techniques

### 1. Config Evaluation via `FromExpr` (NOT `semiEval`)

jsoniter-scala uses Scala 3's `FromExpr` typeclass to recursively deconstruct the config builder chain at compile time:

```scala
given FromExpr[CodecMakerConfig] with {
  def unapply(x: Expr[CodecMakerConfig])(using Quotes): Option[CodecMakerConfig] = x match
    case '{ CodecMakerConfig } => Some(CodecMakerConfig)
    case '{ ($x: CodecMakerConfig).withTransientDefault($v) } => Some(x.valueOrAbort.withTransientDefault(v.valueOrAbort))
    case '{ ($x: CodecMakerConfig).withFieldNameMapper($v) } => Some(x.valueOrAbort.copy(fieldNameMapper = ExprPartialFunctionWrapper(v)))
    // ... 30+ builder method patterns ...
    case other => report.error(s"Can't interpret ${other.show}"); None
}
```

The `ExprPartialFunctionWrapper` wraps function expressions — field name mappers are kept as `Expr[PartialFunction]` and applied at compile time via the macro, not at runtime.

**Context**: jsoniter-scala uses `FromExpr` because it's a native Scala 3 macro with no cross-compilation layer. Each builder method (`.withTransientDefault(true)`) is matched as an AST pattern. This is Scala 3-specific and wouldn't work cross-compiled to Scala 2.

Hearth's `Expr.semiEval` serves the same purpose but is more general — it evaluates any expression via runtime reflection, including constructor calls, field access, and function application. It already handles `JsoniterConfig.default` and builder chains like `JsoniterConfig().withSnakeCaseFieldNames`. No `FromExpr`-style pattern matching is needed in kindlings.

### 2. Single Loop with `l < 0` Sentinel (NO Dispatch Duplication)

```scala
var l = -1
while (l < 0 || in.isNextToken(',')) {
  l = in.readKeyAsCharBuf()
  <dispatch on l>
}
```

The `l < 0` trick merges the first-read and loop-body into one: on the first iteration `l = -1` so `l < 0` is true and the loop runs without checking for a comma. On subsequent iterations, `l >= 0` so `in.isNextToken(',')` controls continuation.

**Lesson**: Our code duplicated the dispatch chain — once before the `while` and once inside it. This doubles the method size. jsoniter avoids it entirely with this sentinel pattern. This single change could halve our method size and improve JIT behavior.

### 3. Hash-Based Field Dispatch for Large Objects

For ≤ 8 fields with total name length ≤ 64, jsoniter uses a simple if-else chain:
```scala
if (in.isCharBufEqualsTo(l, "name")) { ... }
else if (in.isCharBufEqualsTo(l, "age")) { ... }
else in.skip()
```

For larger objects, it switches to hash-based `match` with `@switch`:
```scala
(in.charBufToHashCode(l): @switch) match {
  case 0x12345 => if (in.isCharBufEqualsTo(l, "name")) { ... } // collision bucket
  case 0x67890 => if (in.isCharBufEqualsTo(l, "age")) { ... }
  case _ => in.skip()
}
```

Hash collisions are handled by nesting if-else chains within each hash bucket.

**Lesson**: For `SimpleCC` (3 fields), the if-else chain is optimal. But for `Person` (6 fields) and `Event` (sealed trait with nested objects), hash dispatch would be significantly faster. We should implement the same threshold: ≤8 fields → if-else, >8 fields → hash match.

### 4. Manual AST Building (NOT Quotes) for Variables

jsoniter builds `ValDef` AST nodes directly for mutable variables:
```scala
val sym = symbol(s"_$mappedName", fTpe, Flags.Mutable)
val valDef = ValDef(sym, Some(defaultValue))
readVars.addOne(valDef)
```

And references them via `Ref(readVars(i).symbol)`.

**Lesson**: jsoniter doesn't use quoted expressions for vars — it builds the AST trees manually. This gives fine-grained control over the generated tree structure. Hearth's `ValDefs.createVar` is the cross-compilation equivalent, and our experiments showed it generates correct code. The issue wasn't the var creation mechanism but the method structure around it.

### 5. Method Splitting via `withDecoderFor` / `withEncoderFor`

Each distinct type gets its own decoder method (`d0`, `d1`, ...) and encoder method (`e0`, `e1`, ...):

```scala
def withDecoderFor[T](refKey, arg, in)(f) =
  Apply(refs.getOrElse(refKey, {
    val sym = Symbol.newMethod(spliceOwner, s"d${refs.size}", MethodType(...))
    refs.update(refKey, Ref(sym))
    defs.addOne(DefDef(sym, params => Some(f(...).asTerm)))
    Ref(sym)
  }), List(in.asTerm, arg.asTerm))
```

This pools methods by `DecoderMethodKey(tpe, isStringified, discriminator)` — same type+config reuses one method. All method definitions are collected in `defs: ListBuffer[Definition]` and emitted in a `Block(defs.toList, codecDef)`.

**Lesson**: This is essentially the same pattern as our `ValDefsCache` + cached defs. jsoniter names them `d0, d1, ...` while we use `decode_SimpleCC, decode_Int, ...`. The key difference: jsoniter puts ALL defs and the codec class in one `Block`, while we use `cache.toValDefs.use`. The effect is similar.

### 6. Bitmask Required-Field Tracking

Instead of `Array[Boolean]` or per-field checks, uses packed `Int` bitmasks:

```scala
var p0: Int = -1  // bits 0-31 for fields 0-31
var p1: Int = 7   // bits 0-2 for fields 32-34
```

Each field read clears its bit: `p0 = p0 ^ (1 << fieldIndex)`
After the loop: `if (p0 != 0) in.requiredFieldError(f1(Integer.numberOfTrailingZeros(p0)))`

`f1` is a pre-built lookup function from bit index to field name.

**Lesson**: This is extremely compact — 1 bit per field, 32 fields per Int. Our current code uses `Array[Boolean]` which is 1 byte per field + array allocation. For `SimpleCC` (3 fields), both are negligible. For `Person` (6 fields) or larger, the bitmask is significantly more cache-friendly.

### 7. Zero Closures in Decode Path

The entire decode path is built from AST nodes: `ValDef`, `Assign`, `If`, `While`, `Match`, `Block`. No `Function` objects are ever created at runtime for the decode logic. The only lambdas are:

- Macro-time Scala functions that generate `Expr` values (these don't exist at runtime)
- Collection read helpers that use `genReadCollection(builder, x => genReadVal(...), ...)` — but even these generate inline code, not runtime lambdas

**Lesson**: Our `readObjectDirect` approach creates a `(String, JsonReader) => Unit` lambda at runtime. Even our fully-inline `ValDefs.createVar` approach still generates the dispatch chain as spliced expressions, which is equivalent — but the by-name `construct: => A` parameter in `readObjectDirect` does create a `Function0`. The fully-inline approach (without `readObjectDirect`) matches jsoniter's zero-closure pattern.

### 8. `readKeyAsCharBuf` + `isCharBufEqualsTo` (NOT `readKeyAsString`)

jsoniter reads field names as char buffers without allocating `String` objects:
```scala
l = in.readKeyAsCharBuf()           // returns length, stores bytes internally
in.isCharBufEqualsTo(l, "name")     // compares without String allocation
```

For hash dispatch: `in.charBufToHashCode(l)` computes the hash of the char buffer.

**Lesson**: Our current approach uses `readKeyAsString()` which allocates a `String` per field per decode. For high-throughput scenarios, this is significant. However, since `isCharBufEqualsTo` requires the length `l` as a parameter, and passing `Int` through a lambda causes boxing, we need the inline loop pattern to use it effectively.

## What jsoniter Does That We Don't (Ranked by Impact)

### HIGH Impact
1. **Single loop body (l < 0 sentinel)** — Our dispatch duplication doubles method size, hurting JIT
2. **Zero closures** — Our `readObjectDirect` approach creates Function0 + Function2; fully inline approach needed
3. **readKeyAsCharBuf** — Avoids String allocation per field per decode; needs inline loop
4. **Hash dispatch for >8 fields** — Our linear if-else doesn't scale for Person/Event

### MEDIUM Impact
5. **Bitmask field tracking** — More compact than Array[Boolean], better cache behavior
7. **Method splitting by type** — Similar to our ValDefsCache; minor differences

### LOW Impact (Already Implemented)
6. **Compile-time config evaluation** — Already done via semiEval (hearth 0.3.0-31+)
7. **writeNonEscapedAsciiKey** — Already implemented in our encoder optimization
8. **Pre-computed field names** — Already done via semiEval

## Recommended Implementation Plan

### Phase 1: Fix the inline loop (critical path)
1. Use `var l = -1; while (l < 0 || isNextToken(',')) { l = readKeyAsCharBuf(); dispatch }` pattern
2. This eliminates dispatch duplication AND enables readKeyAsCharBuf in one change
3. No `readObjectDirect` or any runtime helper — fully inline body
4. Expected: significant JIT improvement from halved method size

### Phase 2: Apply across modules
- circe-derivation: same semiEval/FromExpr + inline patterns for field name handling
- avro-derivation: position-based puts already done; apply to decoder
- yaml, ubjson, xml: same config evaluation pattern
- pureconfig, sconfig: field name pre-computation

### Phase 3: Hash dispatch (for large objects)
- Implement hash-based field matching for objects with >8 fields
- Use `charBufToHashCode` + `@switch` match
- Collisions handled by nested if-else chains per bucket

## 2026-11: read path at parity with `JsonCodecMaker`

Measured on Temurin 25 (`KINDLINGS_BENCH_JAVA_HOME`, see `docs/contributing/kindlings-jfr-profiling/SKILL.md`), Scala 3,
`-f 2 -wi 5 -i 10 -prof gc`, on a dev machine shared with other builds (load average 6-20 on 14 cores), so the
throughput errors are large. The allocation numbers (`gc.alloc.rate.norm`) are exact, and the JFR hot-method profiles
(relative self time) back the conclusions.

What was still different from `JsonCodecMaker` on reads, and what changed:

1. **`decodeValue` went through `readNullAsDefaultArgument(in, default, applies)(r => decode(r, config))`**: a function
   value allocated per call and applied from a runtime helper. One `apply` site was shared by all codecs, so it went
   megamorphic in applications. Now the generated `decodeValue` calls the decoder itself. The `null`-as-default check is
   `(default ne null) && JsoniterDerivationUtils.isNullArgument(in)` (a new helper), and it is left out when the type
   cannot take it (primitives, boxes).
2. **A plain `Option` was read with `readOption(in)(r => ...)`**: a closure per decode, capturing the config. It is now
   read in place (`isNextToken('n')` / `readNullOrError` / `new Some(...)`).
3. **Collection fields with a default value** went through `emptyAsDefault(value, default: => A)`: a `Function0` per
   field per decode, also for `Option` fields, where it never replaced anything. `Option`s now skip it, and collections
   check `JsoniterDerivationUtils.isEmptyValue` in place.
4. **Wide case classes** had a presence flag (a `Boolean` local) per field and a check per field after the read loop,
   also for fields with a default value. Upstream instead starts each variable with the default. With a config known at
   compile time and without `checkFieldDuplication`, a field with a default that does not depend on the other fields
   now starts with it. Empty collections are still filled after the loop: built by a factory's builder, they would
   cost an allocation per decode. In JFR, the `Wide20` decoder's self time went from 18% to 9.6% (upstream: 7%).
   `decode_Wide100` shrank to 3697 B, and `Wide100` reads ~5x faster than before. A `String` field with a default is
   read by `readString(default)`, as upstream does: one token check instead of two.
5. **Wrapper-mode ADTs (Kindlings' default)** read the leaf key with `readKeyAsString` (a `String` per value) and
   dispatched through a `String => A` function value. The string form of case objects (`"Leaf"`) used
   `readEnumAsString` with a function value. Both now read the name into the char buffer (`readKeyAsCharBuf` /
   `readStringAsCharBuf`) and compare it in place with `isCharBufEqualsTo`. `SimpleADT` allocation went from 112 to
   64 B/op, the same as upstream.
6. **Discriminator mode (`withDiscriminator`, upstream's default)** went through `readWithDiscriminator`: the
   discriminator value as a `String`, a dispatch closure and an `isLeafName` closure. Each leaf went through
   `readObjectInline`: an `Array[Any]` of boxed values, `readKeyAsString` per key, a `String` index search, and
   `construct` / `dispatch` closures. With a config known at compile time:
   - `requireDiscriminatorFirst` now reads key and value into the char buffer, as upstream does;
   - every leaf goes through the same optimized case-class decoder as top-level case classes. It starts either after
     the discriminator value (`ObjectStart.AfterDiscriminator`) or after the `{` (`ObjectStart.AfterOpen`, for
     `requireDiscriminatorFirst = false`). A later discriminator key is skipped, or reported as a duplicate with
     `checkFieldDuplication`;
   - each leaf decoder is a cached `def` of its own, so the sealed trait's decoder does not grow with its leaves.

   `SimpleADT` (discriminator) went from 0.48x of upstream to faster than upstream, and from 184 to 64 B/op.
7. Found by the extended bytecode-size guard (an ADT of two 64-field leaves in discriminator mode): the sealed trait's
   **encoder** inlined every leaf's fields. It was 8572 B on Scala 2.13, above HotSpot's 8000 B JIT limit. The fields
   of a leaf are now written by a cached `def` per leaf.

What is left, structurally: in `JsoniterManyCodecsBenchmark` (several codecs used in one JVM), Kindlings still reads
`SimpleCC` 5-8% slower (0.92-0.95x over three runs). All Kindlings codecs are instances of one factory class
(`JsoniterDerivationFactories.lazyCodecInstance`) that delegate to per-codec lambdas. Once a JVM has used several
codecs, their `decodeFn.apply` and `nullVal` thunk call sites are megamorphic: two megamorphic calls per
`readFromArray`, where upstream's class-per-codec `decodeValue` is a monomorphic call. Closing this needs either a class
per codec, which reverses the factory-instance decision (`docs/research/anon-vs-lambda/analysis.md`, issue #86), or at
least a factory variant with a constant `nullValue` for types whose `nullValue` is `null` (removing one of the two
calls). `EnumerationFields` by id measured 0.92-0.95x in the runs below and faster than upstream in a JFR run, and
its profile has the same shape as upstream's: it is within the noise of this machine, but worth re-checking on a quiet one.

Before/after (Kindlings vs `JsonCodecMaker`, each reading JSON in its own default format: the `kindlingsSemiAuto` ADT
rows are Kindlings' wrapper objects, the `kindlingsDiscriminator` rows the same JSON as upstream):

| Benchmark | Kindlings before | JsonCodecMaker | ratio | Kindlings after | JsonCodecMaker | ratio | B/op Kindlings before → after (JsonCodecMaker) |
|---|---|---|---|---|---|---|---|
| Read.kindlingsSemiAutoSimpleCC | 26.26M ± 5.15 | 22.67M ± 6.23 | 1.16x | 32.33M ± 0.41 | 32.63M ± 2.15 | 0.99x | 72 → 72 (72) |
| Read.kindlingsSemiAutoPerson | 2.78M ± 0.22 | 2.45M ± 0.41 | 1.14x | 3.04M ± 0.02 | 2.99M ± 0.05 | 1.02x | 1464 → 1464 (1464) |
| Read.kindlingsDiscriminatorSimpleADT | 12.96M ± 1.93 | 26.90M ± 4.64 | 0.48x | 38.93M ± 1.65 | 30.02M ± 3.21 | 1.30x | 184 → 64 (64) |
| Read.kindlingsSemiAutoSimpleADT | 35.37M ± 4.39 | 26.90M ± 4.64 | 1.31x | 46.23M ± 0.75 | 30.02M ± 3.21 | 1.54x | 112 → 64 (64) |
| Read.kindlingsDiscriminatorEvent | 2.52M ± 0.08 | 2.14M ± 0.38 | 1.18x | 2.78M ± 0.10 | 2.61M ± 0.04 | 1.06x | 1752 → 1488 (1488) |
| Read.kindlingsSemiAutoEvent | 2.17M ± 0.29 | 2.14M ± 0.38 | 1.01x | 2.81M ± 0.06 | 2.61M ± 0.04 | 1.08x | 1544 → 1488 (1488) |
| ManyCodecs.kindlingsReadSimpleCC | 28.16M ± 2.85 | 33.73M ± 0.87 | 0.83x | 31.42M ± 0.54 | 34.28M ± 0.39 | 0.92x | 72 → 72 (72) |
| WideRead.kindlingsWide20 | 2.08M ± 0.28 | 2.58M ± 0.41 | 0.80x | 2.83M ± 0.15 | 2.05M ± 0.60 | 1.38x | 824 → 792 (808) |
| WideRead.kindlingsWide100 | 91.4k ± 16.3 | 60.9k ± 10.7 | 1.50x | 454.9k ± 12.6 | 75.9k ± 3.3 | 5.99x | 1840 → 1824 (1824) |
| Enumeration.kindlingsReadByName | 4.55M ± 0.42 | 4.18M ± 0.18 | 1.09x | 5.11M ± 0.14 | 4.22M ± 0.18 | 1.21x | 344 → 344 (464) |
| Enumeration.kindlingsReadById | 4.30M ± 0.81 | 5.47M ± 0.29 | 0.79x | 6.05M ± 0.05 | 5.33M ± 0.49 | 1.14x | 344 → 344 (440) |
| Enumeration.kindlingsReadFieldsByName | 19.36M ± 1.62 | 17.72M ± 1.56 | 1.09x | 20.14M ± 0.69 | 19.15M ± 1.04 | 1.05x | 32 → 32 (32) |
| Enumeration.kindlingsReadFieldsById | 19.87M ± 4.23 | 25.40M ± 2.12 | 0.78x | 24.94M ± 3.00 | 27.04M ± 0.95 | 0.92x | 32 → 32 (32) |
