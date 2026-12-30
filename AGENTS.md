# AGENTS

## Project Overview

**Kindlings** provides type classes (re)implemented with [Hearth](https://github.com/kubuszok/hearth/) to kick-off the ecosystem — cross-compiled (Scala 2.13 + 3) type class derivation using Hearth's macro-agnostic APIs.

- **Scala Versions**: 2.13.18, 3.8.4 | **Platforms**: JVM, Scala.js, Scala Native | **Build Tool**: SBT

## MCP — Always verify APIs via MCP before using them

The Metals MCP server is `metals`, from the `metals@kubuszok` plugin enabled in `.claude/settings.json` (one headless Metals per worktree/session; see the plugin's `metals-mcp` skill). It imports one Scala version at a time, so check the other one with sbt. Query definitions/types/symbols, check compilation errors before running sbt. Fix MCP issues before running sbt to avoid long feedback loops.

## Agent skills: `hearth` plugin, and keeping the `kindlings` plugin in sync

Hearth skills (how to write macros with Hearth) are **not** kept in this repository. They come from the `hearth`
plugin of the [`kubuszok/agent-skills`](https://github.com/kubuszok/agent-skills) marketplace, enabled for this
project in `.claude/settings.json` (`hearth@kubuszok`). Skills below named `hearth-*` refer to that plugin. If a
Hearth skill is wrong or missing something, fix it in `agent-skills` (local clone: `../agent-skills`), not here.
`docs/contributing/` keeps only Kindlings-maintenance skills (`kindlings-*`).

**Every change to how Kindlings behaves for users must be reflected in BOTH places:**
 - the user guide in `docs/user-guide/` (and `feature-parity.md` when it changes a difference from upstream), and
 - the `kindlings` plugin skills in `agent-skills` (`plugins/kindlings/skills/`, e.g. `kindlings-<module>`,
   `kindlings-troubleshooting`, `kindlings-migration`; bump `metadata.library-version` and the plugin version on
   release, following that repository's `AGENTS.md`).
This covers new/changed APIs, configuration options and defaults, settings keys, error messages, supported types,
parity changes, fixed bugs and known gotchas. The `kindlings` skills describe the **released** version, so skill
changes for unreleased behaviour are not pushed to `agent-skills` master: write them in an "## agent-skills" section
of the PR description (or "none: <reason>"). After the PR merges, apply those changes to the running **draft**
`agent-skills` PR (branch `kindlings-next`, titled `kindlings: next release (merge after release)`), which is kept up
to date with Kindlings master and marked ready only after the release is deployed. Follow
`docs/contributing/kindlings-release/SKILL.md`. Fixes to skills that are wrong about an already released version can go
to `agent-skills` directly.

## Global Rules

 - **Kindlings stress-tests Hearth.** When a Hearth bug is discovered, create a
   reproducer in `docs/research/` and keep the failing test in shared test directories.
   Do NOT hide failures by moving tests to platform-specific directories (`scala-2/`,
   `scala-3/`, `scalajvm/`). Those are only for platform-specific language features or
   dependencies available on one platform only.
 - **sbt server**: follow the `sbt@kubuszok` plugin (always `sbt --client "a ; b"`, its hooks enforce it and shut down worktree servers).
 - **Redirect sbt output**: `sbt --client "module/clean ; test-jvm-2_13" 2>&1 | tee /tmp/sbt-output.txt`
   Then inspect with `grep`/`tail`/`head`. Only re-run sbt if code was modified.
 - Only run sbt `compile`/`test` after MCP shows no compilation issues.
 - **Do not modify `dev.properties`** — used by the developer for IDE platform focus.
 - **Do not add yourself as co-author** — no `Co-Authored-By: Claude ...` in commits.
 - **Keep the runtime / compile-time package split strict.** The FAQ section "Which parts of Kindlings end up in my
   application at runtime?" tells users to delete `hearth.kindlings.*.internal.compiletime` (and the other
   compile-time-only packages listed there) from their fat JARs. Code that macro-generated code calls goes in
   `internal.runtime` or the public package, never in `internal.compiletime`. If a macro starts generating code that
   refers to a package listed as compile-time only, move that package to the runtime table instead. CI enforces this with
   `scripts/check-runtime-packages.scala` (adapted from Hearth's script; run it with
   `scala-cli run scripts/check-runtime-packages.scala -- --test-classes-glob 'target/out/jvm/scala-3.*/*/test-classes'`
   after compiling the tests).

### Project matrix structure

Uses **sbt-projectmatrix** (not sbt-crossproject). **Do NOT use** `++` version switching or `scalaCrossVersion`.

**Naming** (since the sbt 2.1 upgrade): no suffix = Scala 3 JVM, `2_13` = Scala 2.13 JVM, `JS`/`JS2_13` = Scala.js,
`Native`/`Native2_13` = Scala Native.
Example: `fastShowPretty` (3 JVM), `fastShowPretty2_13` (2.13 JVM), `fastShowPrettyJS` (3 JS).

### Test aliases

| `test-jvm-2_13` | `test-jvm-3` | `test-js-2_13` | `test-js-3` | `test-native-2_13` | `test-native-3` |
|---|---|---|---|---|---|

**JVM-only by default** — JS/Native are slow (Native can OOM). CI covers all platforms.

## Incremental Compilation Gotchas

 - **Always clean after macro changes** — incremental compilation does NOT re-expand macros.
 - Clean specific module: `sbt --client "module/clean ; module2_13/clean ; test-jvm-2_13 ; test-jvm-3"`
 - Nuclear option: `sbt --client clean` then `sbt --client "test-jvm-2_13 ; test-jvm-3"`
 - **sbt 2 build cache**: `clean` restores compiler outputs from the content-addressed disk cache (`~/.cache/sbt`), so
   test classes compiled from *stale macro expansions* can come back after a macro change. If tests still behave like
   the old macro after `clean`, run `sbt --client cleanFull` (a build-level command, not per project: it clears sbt's
   local caches while keeping the warm server) and rebuild.

## Cross-Quotes and Macro-Agnostic APIs

Code uses `Expr`, `Type`, etc. from **Hearth's API**, NOT `scala.quoted.Expr` or `c.Expr`:
- `Expr.quote { ... Expr.splice { ... } }` — cross-platform quotes/splices
- `Type.of[A]`, `Type.Ctor1.of[F]` — cross-platform type representations
- Traits mix in `MacroCommons` and `StdExtensions` for the full API
- Scala 3: `inline def` + `${ ... }` with `MacroCommonsScala3`; Scala 2: `def ... = macro` with `MacroCommonsScala2`

## Cross-Compilation Pitfalls

See the `hearth-cross-compilation-pitfalls` skill (`hearth@kubuszok` plugin) for the full live list.
The most load-bearing entries to keep in mind for any macro work:

- **Sibling `Expr.splice` isolation (Scala 3)** — each splice gets its own `Quotes`; for
  multi-method type-class instances **derive everything at `Q0` using `ValDefsCache`,
  then call cached `def`s by name from inside each splice**. See
  the `hearth-def-caching` skill. Do **not** use `LambdaBuilder` as a
  workaround — that was a misdiagnosis; the real fix is `cache.toValDefs.use` placement.
- **`summonExprIgnoring` vs OOM** — always pass the library auto-derivation methods to
  ignore, otherwise summoning recurses into them and OOMs the compiler.
- **`IsMap` before `IsCollection`** — `Map <: Iterable`, so check `IsMap` first.
- **~~`Type.Ctor2.of[Function1].unapply` wrong on Scala 3~~** — fixed in kubuszok/hearth#389 (subtypes are now
  decomposed via their base type). Use plain `Type.CtorN.of[F]`; the `fromUntyped(of[F].asUntyped)` wrapper is no
  longer needed.
- **Entry point for `F[_]` / `Alg[_[_]]`** — the bundle method takes an implicit `Type.Ctor1[F]` / `Type.CtorK1[Alg]`
  and the code generated by `@CrossMacro` supplies it on both Scala versions.
- **Macro entry points: `@hearth.CrossMacroBundle` / `@hearth.CrossMacro`** — one layout in every module:
  - put `@CrossMacroBundle` directly on the shared `XxxMacrosImpl` trait (it generates the Scala 2 and Scala 3 bundle
    classes in the trait's companion), and write each entry point ONCE, in shared sources:
    `@CrossMacro def derived[A](implicit config: Config): TC[A] = CrossMacroBundle[XxxMacrosImpl](_.deriveTC[A](config))`
    (`CrossMacroBundle[B].whitebox(...)` for whitebox / `transparent inline`, e.g. the optics evidences). No per-version
    bundle class, `def ... = macro ...` or `inline def ... = ${ ... }`;
  - the traits the bundle needs go into the Impl's `extends` or self-type (self-type traits are mixed into the generated
    bundle). A trait needed on one Scala version only is defined in both `scala-2/` and `scala-3/` (trivial on the
    other one): circe `SemiEvalConfigPlatform`, jsoniter/ubjson `CodecMacrosPlatform`, avro `NotNestedInAvroDerivation`;
  - a separate annotated trait (`@CrossMacroBundle trait ArbitraryMacros extends ArbitraryMacrosImpl with
    CogenMacrosImpl { override ... }`) only when one bundle needs members of its own; inherited methods are forwarded,
    so it has no forwarding methods;
  - `@nowarn` works in an annotated trait as anywhere else;
  - rules: the entry point passes ALL its parameters to the bundle method, in order and in the same parameter lists
    (implicits too); varargs arrive as `VarArgs[A]`; in an implicit class the receiver is passed first
    (`_.toJson[A](value, config)`, it becomes an extension method on Scala 3), or left out when it is only syntax
    (`implicit class ShowDerived(companion: Show.type)` → `_.deriveShow[A]`); on Scala 2 a type argument must be a type
    parameter of the entry point (or its class) or a type without type arguments, so add a small bundle method when the
    shared one needs an applied type (optics `modifyPath`, which fixes `P = ModifyPath[S, A]`); an entry point cannot be
    implicit on one version only (sconfig `ConfigReader.derived` is written per version); a trait that must keep
    version-specific members for binary compatibility (circe `Kindlings*CompanionCompat`, optics `OpticsSyntax`) has its
    entry points written in both versions;
  - the module needs `.settings(hearthMacroAnnotations *)` (`-Ymacro-annotations` on Scala 2). Hand-written entry
    points remain only where the macro is not a Hearth bundle (parser's quasiquote / `quotes.reflect` code generators,
    circe's Scala 2 `@JsonCodec` macro annotation, the integration-test fixtures that emulate third-party macros).
- **Kinds Hearth does not ship (`Resource[F[_], A]`, `Bifunctor[F[_, _]]`)** — define a user-defined type constructor
  (a trait extending `Type.Ctor`, by hand or with `@hearth.GenerateCtor`): di-cats `CtorK1AndProper`, cats-derivation
  `BiTypeClassCtor` (also applied to constructors read with `Type.decompose2`).
- **`Type.of[A]` bootstrap cycle in extensions** — see the pitfalls skill.
- **`IsValueType` intercepts single-element named tuples (Scala 3)** — guard every
  `HandleAsValueTypeRule` with `if (Type[A].isNamedTuple)` before the `IsValueType`
  match. See pitfalls skill and `docs/contributing/kindlings-new-module/requirements.md` § REQ-5.
- **`isInstanceOf` on parameterless Scala 3 enum vals** — erased at runtime, emits
  "unchecked type test" warning at the macro expansion site (not suppressible by
  `@nowarn` on the source). Use `SingletonValue.unapply` + reference equality (`eq`)
  for two-value comparisons (Eq, Order, Diff rules). See enum rules skill and REQ-12.
- **Collections of expressions: one flat call, never a fold with `::` / `+:` / `:+`** — use `listOf(exprs)`
  (derivation-commons `FlatLists`), or directly
  `Expr.quote(List[A](Expr.splice(VarArgs.from[A](exprs))*))` where it is not available (`di`, `mock`).
  `exprs.foldRight(Expr.quote(List.empty[A]))((e, acc) => Expr.quote(Expr.splice(e) :: Expr.splice(acc)))` nests the
  tree a few levels per element (`x :: rest` is `{ val elem = x; rest.::(elem) }`): ~100 fields exceeded Scala 3.10's
  recursion limit ("Recursion limit exceeded" / `RecursionOverflow`). Raising `-Xmax-fuel` or `-Xss` is not a fix: it
  would have to be done in every user's build. Checked by `scripts/check-macro-conventions.sh`.
- **`derives` on generic types forces auto-derivation of type parameters** — Scala 3
  synthesizes `using KindlingsXxx[A]` for each type parameter, which triggers
  `KindlingsXxx.derived[A]` for concrete types like `String`. Without a built-in type
  rule (REQ-4), `String` falls through to the collection rule as `Iterable[Char]`.
  Every serde module **must** have `HandleAsBuiltInTypeRule` before the collection rule.

## Standard extensions, `LambdaBuilder`, and def-caching rules

- **Load standard extensions exactly once per macro bundle.** See
  the `hearth-standard-extensions` skill. The shared implementation
  lives in `derivation-commons` (`hearth.kindlings.derivation.compiletime.LoadStandardExtensionsOnce`);
  per-module thin delegates re-export it in each module's `internal.compiletime` package.
  Use `ensureStandardExtensionsLoaded()` instead of calling
  `Environment.loadStandardExtensions()` directly. Issue `kubuszok/kindlings#65`.
- **`LambdaBuilder` only for collection/Optional iteration lambdas.** Strict rule, no
  exceptions. See the `hearth-lambda-builder` skill. For
  multi-method type-class instances or any other shape that needs pre-derived helper
  functions, use the def-caching pattern instead.
- **Def-caching is the answer to multi-method instances and sibling-splice isolation.**
  See the `hearth-def-caching` skill. The recipe: shared `ValDefsCache`,
  derivation in `Q0` via `forwardDeclare` + `buildCachedWith`, helper-call functions
  retrieved via `cache.getNAry`, outer `cacheState.toValDefs.use` wrapping the entire
  `Expr.quote { new T[A] { … } }`. Reference implementations: `cats-derivation`
  `HashMacrosImpl` (two-method) and `jsoniter-derivation`
  `deriveCombinedCodecTypeClass` (five-method, parallel derivation via `parTuple`).
- **Multi-method derivation must use `parTuple` for error aggregation.** Sequential
  `for`-comprehensions short-circuit on the first failure, hiding errors from
  later-derived method bodies. `parTuple` (on `MIO`) runs both derivations and
  aggregates errors. The exception is when two derivations share `MLocal` state via the
  rule chain — parallel branches fork an `MLocal(initial)(fork)(join)`, so a branch that reads state populated
  by another branch will silently see a stale fork. (`ValDefsCache.mlocal` is not forked: it is
  `MLocal.unsafeSharedParallel`, so the second branch sees the defs cached by the first.) See
  `def-caching-skill.md` § "Deriving multiple method bodies in PARALLEL via parTuple".
- **Subtypes of sealed types come from `EnumCasesSupport`** (`derivation-commons`, mixed in through `DerivationPolicy`),
  on top of Hearth's `Enum.Cases`: the order is the same in every build and the encoder, decoder and schema agree about
  the subtypes. Modules which write a nested sealed type inside of its own name use `directCasesOf`/`directSubtypesOf`,
  those which flatten it use `enumCasesOf(enumm).expandWhere(nested => !hasUserInstance(nested))` and `subtypesOf`.
  `hasUserInstance` only summons (with `summonExprIgnoring`): never ask whether the instance could be derived, it always
  could. Match with `matchOnSubtypes`/`parMatchOnSubtypes`: they fail the derivation for a non-abstract sealed class,
  whose own instances would be a `MatchError`.
- **User-provided implicits must override built-in derivation rules.** Order rules so
  that `*UseImplicitWhenAvailableRule` runs before any built-in / value-type / collection
  rules; always go through `summonExprIgnoring` with the library's auto-derivation
  methods passed in.
- **Cache summoned implicits as `lazy val`s, intermediate recursive derivations as
  `def`s.** Use `ValDefBuilder.ofLazy` for summoned/standalone instances and
  `ValDefBuilder.ofDef*` (with `cache.forwardDeclare` + `cache.buildCachedWith`) for
  recursive helpers.
- **Use factory methods instead of anonymous classes for final instances.** See
  `docs/contributing/kindlings-factory-instance/SKILL.md`. For monomorphic type classes
  (kind `*`), use lambda factories. For polymorphic type classes (kind `* → *`), use the
  erasure-based factory with `Witness1`/`Witness2` witness types. Factory methods live in
  each module's `internal/runtime/` package. Issue `kubuszok/kindlings#86`.

## Configurable derivation timeout

All derivation modules use `DerivationTimeout` from `derivation-commons`
(`hearth.kindlings.derivation.compiletime.DerivationTimeout`). Default: 5 seconds.
Override per-module via `-Xmacro-settings`:

```
-Xmacro-settings:jsoniterDerivation.timeout=300s
-Xmacro-settings:catsDerivation.timeout=5m
-Xmacro-settings:circeDerivation.timeout=5000ms
```

Supported formats: plain integer (seconds), and anything `scala.concurrent.duration.Duration` parses (`Ns`, `Nms`,
`Nm`, `1.5s`, `500 millis`, `1h`; read with Hearth's `Data#asFiniteDuration`).
Each module reads from its own settings namespace (e.g. `jsoniterDerivation`, `catsDerivation`).
Invalid values emit a compiler warning and fall back to default.

## Configurable derivation policy (issue #85)

Global, per-library opt-out of automatic (structural) derivation. Shared mechanism in `derivation-commons`
(`hearth.kindlings.derivation.compiletime.DerivationPolicy`), reusing the same `derivationSettingsNamespace` as the
timeout. Keys: `<ns>.policy.enabled=always-allowed|opt-in` (default `always-allowed`),
`<ns>.policy.allowedScopes=<fqn>[;<fqn>]` (package-prefix aware; split on `;`/`|`, **never `,`** — Scala 3 splits a
single `-Xmacro-settings` option on commas, Scala 2 does not), `<ns>.policy.optInByImport=true|false` (default `true`).
Enforced once per macro expansion by a single root rule (`checkDerivationPolicyOncePerExpansionFor[A]`) inserted into
each `Rules(...)` chain right after the use-implicit/use-cached rules and before any derivation rule — so found
implicits and cached recursive types stay unconditional, and the rule itself skips types that are not structural
(built-ins, collections, `Option`, `Either`, value types, tuples, named tuples), so `derived[List[User]]` is only gated
if `User` needs structural derivation. The enclosing scope is read from Hearth's `enclosingScope` (full names of the
enclosing owners; since kubuszok/hearth#477 it also works for an untyped `val e = X.derived[A]` and a
`val errors = compileErrors(...)`). Polymorphic (HKT) derivations
without a `*`-kinded rule chain (cats/cats-tagless `deriveXxx[F]`) instead call `enforceDerivationPolicyOrAbort` once at
the entry point. Opt-in-by-import
uses an `AllowDerivation` marker (parallel to `LogDerivation`) exposed from each module's `policy` package object.
To wire it into a module, follow `docs/contributing/kindlings-derivation-policy/SKILL.md`. Reference impl:
`fast-show-pretty`. Tested in `derivation-commons` (`DerivationPolicySpec`, pure logic) and the `derivation-policy-tests`
module (end-to-end). User docs: `docs/user-guide/derivation-policy.md` + FAQ.

Hearth source is at `../hearth/` when documentation is insufficient.
The `hearth-getting-started` skill has the docs links and an API cheat sheet (`api-reference.md`).

## Hearth documentation and API reference

- **`hearth-getting-started`** skill — finding docs, setup, API cheat sheet (`api-reference.md`)
- **`hearth-debugging`** skill — debug utilities, derivation logs, flame graphs
- **`hearth-macro-review`** skill — production-readiness (self-)review of a macro; run it before finishing macro work
- Check `build.sbt` for `versions.hearth` — use `https://scala-hearth.readthedocs.io/en/latest/` for SNAPSHOT, `/en/<version>/` for stable

## Skills routing

### Type class derivation (split into focused skills)

- `hearth-type-class-derivation` skill — rule architecture, context, MIO, caching
- `hearth-case-classes-and-enums` skill — case class / enum / sealed trait derivation, decoder construction, matchOn
- `hearth-hkt-derivation` skill — polymorphic (HKT) derivation, erased approach
- `docs/contributing/kindlings-new-module/SKILL.md` — bootstrapping a new module, requirements checklist
- `docs/contributing/kindlings-debugging/SKILL.md` — debugging derivation, logging, error hierarchy
- `docs/contributing/kindlings-derivation-policy/SKILL.md` — wiring the per-library derivation policy (issue #85): `AllowDerivation` marker, `policy` package object, gating the structural rules
- `docs/contributing/kindlings-upstream-oracles/SKILL.md` — differential tests against upstream libraries (`upstream-oracle-tests`): exact expected differences, and testing downstream reports at the owning layer (no cross-project canaries)

Reference implementations:
- `FastShowPrettyMacrosImpl.scala` — **encoder-style** derivation (reading fields)
- `circe-derivation/DecoderMacrosImpl.scala` — **decoder-style** derivation (constructing types)
- `jsoniter-derivation/CodecMacrosImpl.scala` — **combined codec** (encoder + decoder)

### Non-derivation macro modules & DSL parsing (di / mock / optics)

For macros that are NOT type-class derivation — wiring (`di`), mocking (`mock`), or a
path/selector DSL (`optics`) — follow:

- `hearth-expr-parsing-dsl` skill — parsing selector/path lambdas
  (`_.a.b.each.when[T]`) with `DestructuredExpr`, building marker-based optics-like DSLs
  (per-platform markers + invariant evidence + `@compileTimeOnly`), `CaseClass`
  copy-with-modification, non-exhaustive `MatchCase`, runtime-typeclass delegation, and the
  non-derivation 3-layer module recipe.
- `hearth-cross-compilation-pitfalls` skill (pitfalls #17–#18) and `hearth-expr-parsing-dsl` — `classOf` vs
  `ClassTag`, `java.lang.Class` shadowing, `@compileTimeOnly`, invariant evidence,
  context-function eta-application.

Reference implementations: `di/.../WiringMacrosImpl.scala` (wiring + `wiredInModule`),
`mock/.../MockMacrosImpl.scala` (`AnonymousInstance` mocks, `this.type`/ctor-arg overrides),
`optics/.../ModifyMacrosImpl.scala` (the path DSL).

The `parser` module (yacc-style grammars compiled to LALR(1) tables) is also non-derivation: it reads the grammar
block with Hearth's `DestructuredExpr` (the shared `GrammarExtractor`; the per-version `GrammarMacros` keep only code
generation) into a shared IR analysed by plain-Scala compile-time code
(`GrammarCompiler`, `Lalr`, `LexerBuilder`, `LL1`); `CodegenPlan` plans the generated code (per-production `reduce`,
the `String` lexer) and `DescentPlan` the recursive-descent fast path of LL(1) grammars (`GeneratedReductions.descend`:
it never reports errors, it throws `DescentBail` and the machine re-parses; `DescentSpec` checks both agree) that the
per-version bridges emit. `.as[C]` resolves collections and value types through `IsCollection`/`IsValueType`
(`CollectionCodegen`). Design and status: `docs/research/parser-library-research.md`; performance:
`docs/research/parser-vs-jawn.md`; user docs: `docs/user-guide/parser*.md`.
`DslSequences.scala` is generated by `scripts/gen-parser-dsl-sequences.py`. Effect runtimes live in separate modules
(`parser-cats-effect`: `ParserEngine[F]` for `Async`/`Sync`; `parser-fs2`: `Pipe`s over `Parser.pushMachine`); built-in
Scala effects stay in `parser`.

### Runtime performance — follow `docs/contributing/kindlings-runtime-perf/SKILL.md`

When optimizing the runtime performance of generated codecs/encoders/decoders. Key techniques:
- `semiEval` for compile-time config evaluation (eliminate runtime `config.fieldNameMapper(name)` calls)
- `ValDefs.createVar` for typed local vars (eliminate `Array[Any]` boxing of primitives)
- Sentinel loop pattern (`var l = -1; while (l < 0 || ...)`) to avoid dispatch duplication
- Inline built-in decoding AND encoding (direct `reader.readInt()` / `writer.writeVal(x.name)` instead of def indirection)
- Inline collection/map loops (direct `while` loop with def calls instead of runtime helpers with `Function1` lambda dispatch)
- `toValDefs.use` must wrap the entire type class instance, not just a method body (cached `lazy val`s are local and re-init per call otherwise)
- Position-based record access (`record.put(index, value)` instead of string-keyed lookups)
- `writeNonEscapedAsciiKey` for known ASCII field names

Reference analysis: `docs/research/jsoniter-codegen-techniques.md`, `docs/research/perf-regression-analysis.md`

### Running benchmarks — pin the JDK

JMH forks run on `$KINDLINGS_BENCH_JAVA_HOME` (Temurin 25, HotSpot C2; GraalVM CE's JIT skews Kindlings' factory+lambda
instances by ~20%). Start the sbt server with it set: `sbt --client shutdown; export
KINDLINGS_BENCH_JAVA_HOME="$(cs java-home --jvm temurin:25)"`, then `sbt --client 'benchmarks/Jmh/run ...'`. Unset, `Jmh/run`
warns and uses the server's JDK. Check `# VM version` / `# VM invoker` in JMH's header. Details:
`docs/contributing/kindlings-jfr-profiling/SKILL.md` § "Pin the benchmark JDK".

### Profiling benchmarks (JFR) — follow `docs/contributing/kindlings-jfr-profiling/SKILL.md`

When profiling JMH benchmarks to find the hot spot before applying a runtime-perf optimization.
Covers JFR execution **sampling** (any JDK, the current workflow) and deterministic **method
timing/tracing** (`jdk.MethodTiming` / `jdk.MethodTrace`, JEP 520, JDK 25+ — available on the
pinned Temurin 25, falls back to sampling on Temurin 17/CI). Exact `-prof jfr` commands,
custom `.jfc` filters, discovering synthetic generated-codec method FQCNs, and `jfr view` analysis.
Distinct from Hearth's MIO `.speedscope.json` flame graphs, which profile compile-time expansion.

### Factory instance pattern — follow `docs/contributing/kindlings-factory-instance/SKILL.md`

When generating the final `new TypeClass[A] { ... }` expression, use factory methods + lambdas
instead of anonymous classes. Benchmark data: `docs/research/anon-vs-lambda/analysis.md`.

### Cats type class derivation — `cats-derivation/` module

Derives type classes from cats/alleycats for case classes and sealed traits:

- **Monomorphic** (kind `*`): Show, Eq, Order, PartialOrder, Hash, Semigroup, Monoid, CommutativeSemigroup, CommutativeMonoid, Empty
- **Polymorphic** (kind `* → *`): Functor, Contravariant, Invariant, Apply, Applicative, Foldable, Traverse, Reducible, NonEmptyTraverse, SemigroupK, MonoidK, Pure, EmptyK, NonEmptyAlternative, Alternative, ConsK

Key reference files:
- `SemigroupMacrosImpl.scala` — monomorphic derivation (summon field instances, combine pairwise)
- `FunctorMacrosImpl.scala` — polymorphic derivation (erased approach, two-probe field classification)
- `ConsKMacrosImpl.scala` — polymorphic with nested field handling (`Type.decompose1` + `Type.CtorK1#apply` to summon for a field's type constructor, runtime helper, carry-and-absorb algorithm)
- `ContravariantMacrosImpl.scala` — Function1 field classification using `Type.Ctor2.of[Function1]`
- `ApplicativeMacrosImpl.scala` — composed derivation (pure + map + ap body builders)
- `NonEmptyAlternativeMacrosImpl.scala` — multi-trait composition (Applicative + SemigroupK patterns)

### Collection & map integration — follow the `hearth-standard-extensions` skill (`writing-providers.md`)

- `cats-integration/CatsCollectionAndMapProviders.scala` — reference for **collection/map providers** (NonEmptyList, NonEmptyVector, NonEmptyChain, Chain, NonEmptyMap, NonEmptySet)
- `cats-integration/runtime/CatsConversions.scala` — reference for **runtime helper pattern** (Newtype aliases)

Key patterns: helper method pattern (path-dependent types), runtime helper pattern (Newtype aliases), plain `Type.CtorN.of` for constructor matching (also across the SPI).

### Releasing — follow `docs/contributing/kindlings-release/SKILL.md`

Inventory of user-visible changes since the last tag, docs and release notes, and the `agent-skills` PR (new features,
parity changes, fixed bugs, version bumps) that is merged only after the release is on Maven Central.

### Documentation maintenance — follow `docs/contributing/kindlings-doc-maintenance/SKILL.md`

When writing or editing documentation snippets in `docs/user-guide/`. Covers: `// expected output:` verification syntax, running snippet tests (`just test-snippets`), template variables, using `FastShowPretty.render` for case class output, adding snippets to the ignore list.

### Fixing a bug

1. Write a failing test reproducing the bug
2. Clean affected modules (incremental compilation does not re-expand macros)
3. Verify the test fails, apply fix, clean again, verify all tests pass
4. Cross-platform if relevant: `sbt --client "test-js-3 ; test-native-3"`

### Finishing work in a worktree

Each worktree gets its own sbt server and Metals instance; shutting them down is covered by the `sbt@kubuszok` and `metals@kubuszok` plugins.
