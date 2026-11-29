<p style="text-align: center"><img src="assets/images/logo.svg" alt="Kindlings logo" style="height: 250px" /></p>

<h1 style="margin-bottom:0">Kindlings</h1>
<h2 style="margin-top:0">Hearth-powered sanely-automatic derivation.</h2>

Type class derivation that compiles faster, runs faster, and works the same on Scala 2.13 and Scala 3. Drop-in replacements for derivation in Circe, Jsoniter Scala, Avro, and more — built with [Hearth](https://scala-hearth.readthedocs.io/), powered by macros, free of the trade-offs you've learned to accept.

## Quick start

!!! example "sbt"

    ```scala
    // derivations:
    libraryDependencies += "com.kubuszok" %% "kindlings-avro-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-cats-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-cats-tagless-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-circe-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-diff-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-fast-show-pretty" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-jsoniter-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-pureconfig-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-scalacheck-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-sconfig-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-tapir-schema-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-ubjson-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-yaml-derivation" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-xml-derivation" % "{{ kindlings_version() }}"

    // integrations:
    libraryDependencies += "com.kubuszok" %% "kindlings-cats-integration" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-iron-integration" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-neotype-integration" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-newtype-integration" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-refined-integration" % "{{ kindlings_version() }}"

    // macro utilities (not derivation):
    libraryDependencies += "com.kubuszok" %% "kindlings-di" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-di-cats" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-mock" % "{{ kindlings_version() }}" % Test
    libraryDependencies += "com.kubuszok" %% "kindlings-optics" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-parser" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-parser-cats-effect" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-parser-fs2" % "{{ kindlings_version() }}"

    // extra:
    libraryDependencies += "com.kubuszok" %% "kindlings-jsoniter-json" % "{{ kindlings_version() }}"
    libraryDependencies += "com.kubuszok" %% "kindlings-tapir-openapi-jsoniter" % "{{ kindlings_version() }}"
    ```

!!! example "Scala CLI"

    ```scala
    // derivations:
    //> using dep com.kubuszok::kindlings-avro-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-cats-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-cats-tagless-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-circe-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-diff-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-fast-show-pretty:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-jsoniter-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-pureconfig-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-scalacheck-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-sconfig-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-tapir-schema-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-ubjson-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-yaml-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-xml-derivation:{{ kindlings_version() }}

    // integrations:
    //> using dep com.kubuszok::kindlings-cats-integration:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-iron-integration:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-neotype-integration:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-newtype-integration:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-refined-integration:{{ kindlings_version() }}

    // macro utilities (not derivation):
    //> using dep com.kubuszok::kindlings-di:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-di-cats:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-mock:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-optics:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-parser:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-parser-cats-effect:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-parser-fs2:{{ kindlings_version() }}

    // extra:
    //> using dep com.kubuszok::kindlings-jsoniter-json:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-tapir-openapi-jsoniter:{{ kindlings_version() }}
    ```

??? example "Minimal example"

    ```scala
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::kindlings-circe-derivation:{{ kindlings_version() }}
    //> using dep io.circe::circe-parser:{{ libraries.circe }}

    import hearth.kindlings.circederivation._
    import io.circe._

    case class Person(name: String, age: Int)

    // inline encoding — no implicit needed
    val json: Json = KindlingsEncoder.encode(Person("Alice", 30))
    println(json.noSpaces)
    // expected output:
    // {"name":"Alice","age":30}

    // inline decoding
    val parsed = io.circe.parser.parse("""{"name":"Bob","age":25}""")
    println(parsed.flatMap(KindlingsDecoder.decode[Person](_)))
    // expected output:
    // Right(Person(Bob,25))
    ```

!!! tip "Using a coding agent? Give it the Kindlings skills"

    The `kindlings` plugin of the [kubuszok/agent-skills](https://github.com/kubuszok/agent-skills) marketplace teaches
    coding agents which module to pick, how to configure it, the gotchas and the differences from the upstream
    libraries. In Claude Code:

    ```
    /plugin marketplace add kubuszok/agent-skills
    /plugin install kindlings@kubuszok
    ```

    Codex, Copilot, Cursor, OpenCode, Gemini CLI and sharing the setup with your team: see
    [AI coding agents](#ai-coding-agents).


## Why Kindlings?

Most Scala libraries derive type class instances using Shapeless (Scala 2), Scala 3 Mirrors, or Magnolia. These approaches work, but they come with trade-offs that compound as your project grows: slow compilation, poor error messages, runtime overhead from intermediate representations, and API fragmentation between Scala 2 and Scala 3.

Kindlings takes a different path. Built on [Hearth](https://github.com/kubuszok/hearth), it uses macros to generate code that is closer to what you'd write by hand — while providing a better developer experience than any of the alternatives.

### One API across Scala 2.13 and Scala 3

No conditional imports, no platform-specific code. Your derivation calls look the same regardless of the Scala version. Migration between Scala 2.13 and Scala 3 requires zero changes to your derivation code.

### Recursive derivation out of the box

Kindlings handles recursive data types without lazy wrappers, manual knot-tying, or tricks. No `Lazy[_]`, no `implicit lazy val`, no special configuration — it just works.

```scala
case class Tree(value: Int, children: List[Tree])

// works with every Kindlings module — no special handling needed
```

### Sanely-automatic derivation

In most libraries, you choose between **automatic** and **semi-automatic** derivation — and each comes with trade-offs. Automatic derivation (like `import io.circe.generic.auto._`) is convenient but re-derives instances at every call site, slowing compilation and sometimes producing worse runtime code. Semi-automatic derivation avoids that but requires explicit `implicit val` / `given` boilerplate for every type.

Kindlings eliminates this choice:

- **Semi-automatic is recursive.** `KindlingsEncoder.derived[Person]` derives not just `Person` but also `Address`, `List[Address]`, and anything else reachable — no need to define instances for nested types manually.
- **Automatic imposes no overhead.** For a single derivation site, automatic and semi-automatic produce identical code — same compilation cost, same runtime performance. The generated code is as fast as what you'd write by hand.
- **Errors are informative and actionable.** When derivation fails, you get a clear message telling you exactly which type is missing an instance and where in the hierarchy the problem is.

If the same type is auto-derived at multiple call sites, each site derives independently — but this is still cheaper than Shapeless/Mirrors-based automatic derivation, because Kindlings' macro expansion is lightweight by design.

> For a deeper dive, see [Sanely-automatic derivation](https://kubuszok.com/2025/sanely-automatic-derivation/).

### Debug logging on demand

When derivation fails or you want to understand what the macro produces, enable debug logging with a single import:

```scala
import hearth.kindlings.circederivation.debug._
```

Or globally via a scalac option — no code changes needed:

```
-Xmacro-settings:circeDerivation.logDerivation=true
```

Every module supports both approaches. The output shows exactly what code the macro generates, which rules matched each field, and where summoned implicits came from.

### Flame graph generation on demand

Profile macro compilation performance with Hearth's built-in flame graph support:

```
-Xmacro-settings:hearth.mioBenchmarkScopes=true
-Xmacro-settings:hearth.mioBenchmarkFlameGraphDir=/tmp/kindlings-flamegraphs
```

Generates `.speedscope.json` files you can visualize at [speedscope.app](https://www.speedscope.app/) — useful for diagnosing slow compilation in large projects.

### Macro timeouts prevent runaway compilation

Every derivation module enforces a **5-second timeout** by default. If a macro expansion takes longer than that, compilation fails with a clear error — no more silently waiting minutes for a derivation that will never finish.

If a specific type hierarchy legitimately needs more time, you can raise the limit per module:

```
-Xmacro-settings:circeDerivation.timeout=30s
-Xmacro-settings:jsoniterDerivation.timeout=1m
```

Supported formats: plain integer (seconds), `Ns`, `Nms`, `Nm`.

### No imports for integration modules

Refined types, Iron types, neotypes, scala-newtypes, and Cats collections work automatically. Just add the integration dependency to your build — no imports, no configuration. The macro extension system discovers them at compile time.

```scala
// build.sbt — just add the dependency
libraryDependencies += "com.kubuszok" %% "kindlings-refined-integration" % "{{ kindlings_version() }}"

// your code — no extra imports, refined types just work
import eu.timepit.refined.api.Refined
import eu.timepit.refined.numeric.Positive

case class Order(quantity: Int Refined Positive, item: String)
// Circe/Jsoniter/Avro/... derivation handles Refined fields automatically
```

## Comparison at a glance

| | Kindlings | Shapeless / Mirrors | Magnolia | Library-specific macros |
|---|---|---|---|---|
| Same API on Scala 2.13 and 3 | Yes | No | No | varies |
| Auto derivation without overhead | Yes | No | No | varies |
| Inline derivation | Yes | No | No | some |
| Recursive types (no tricks) | Yes | needs semiauto + `lazy val` / `Lazy` | Yes | varies |
| Clear error messages | Yes | No | partial | varies |
| Code preview | Yes | No | No | rare |
| Named tuples, opaque types | Yes | No | No | rare |
| Scala 3 enums, Java enums | Yes | partial | partial | varies |

## Available modules

| Module | Replaces | Derived type classes |
|---|---|---|
| [kindlings-avro-derivation](avro-derivation.md) | avro4s (JVM only) | `AvroSchemaFor`, `AvroEncoder`, `AvroDecoder` |
| [kindlings-cats-derivation](cats-derivation.md) | kittens | `Show`, `Eq`, `Order`, `Hash`, `Functor`, `Traverse`, and [29 more](cats-derivation.md) |
| [kindlings-cats-tagless-derivation](cats-tagless-derivation.md) | cats-tagless macros | `FunctorK`, `ContravariantK`, `InvariantK`, `ApplyK`, `SemigroupalK`, `Instrument` |
| [kindlings-circe-derivation](circe-derivation.md) | circe-generic-extras | `Encoder`, `Encoder.AsObject`, `Decoder` |
| [kindlings-diff-derivation](diff-derivation.md) | _(original)_ | `Diff` |
| [kindlings-fast-show-pretty](fast-show-pretty.md) | _(original)_ | `FastShowPretty` |
| [kindlings-jsoniter-derivation](jsoniter-derivation.md) | jsoniter-scala `JsonCodecMaker` | `JsonValueCodec`, `JsonCodec`, `JsonKeyCodec` |
| [kindlings-pureconfig-derivation](pureconfig-derivation.md) | PureConfig generic (JVM only) | `ConfigReader`, `ConfigWriter`, `ConfigConvert` |
| [kindlings-scalacheck-derivation](scalacheck-derivation.md) | manual instances | `Arbitrary`, `Cogen`, `Shrink` |
| [kindlings-sconfig-derivation](sconfig-derivation.md) | _(original)_ | `ConfigReader`, `ConfigWriter`, `ConfigCodec` |
| [kindlings-tapir-schema-derivation](tapir-schema-derivation.md) | Tapir `Schema.derived` | `Schema` |
| [kindlings-ubjson-derivation](ubjson-derivation.md) | _(original)_ | `UBJsonValueCodec` |
| [kindlings-xml-derivation](xml-derivation.md) | _(original)_ | `XmlEncoder`, `XmlDecoder` |
| [kindlings-yaml-derivation](yaml-derivation.md) | scala-yaml `derives` | `YamlEncoder`, `YamlDecoder` |

All modules are cross-compiled for Scala 2.13 and 3, on JVM, Scala.js, and Scala Native — except `kindlings-avro-derivation` and `kindlings-pureconfig-derivation`, which are JVM-only.

## Integrations

| Module | Description |
|---|---|
| [kindlings-cats-integration](cats-integration.md) | `NonEmptyList`, `NonEmptyVector`, `NonEmptySeq`, `NonEmptyLazyList`, `NonEmptyChain`, `Chain`, `NonEmptyMap`, `NonEmptySet`, `Validated`, `Const` — handled automatically in all derivation modules |
| [kindlings-iron-integration](iron-integration.md) | Iron constrained types (`A :| C`) — validated on decode, unwrapped on encode (Scala 3 only) |
| [kindlings-neotype-integration](neotype-integration.md) | neotype `Newtype`/`Subtype` — validated with `make` on decode, unwrapped on encode (Scala 3 only) |
| [kindlings-newtype-integration](newtype-integration.md) | scala-newtype `@newtype`/`@newsubtype` (via scala-newtype-compat) — unwrapped on encode, wrapped on decode (JVM only) |
| [kindlings-refined-integration](refined-integration.md) | Refined types (`Refined[A, P]`) — validated on decode, unwrapped on encode |

Add the integration jar to your build and the types work transparently — no imports, no configuration. The macro extension system discovers providers at compile time via SPI.

To make your own library's types work the same way in every Kindlings derivation, see [Your own integration](custom-integrations.md).

## Guides

- [Testing](testing.md) — golden wire-format tests, round-trip properties with derived `Arbitrary`, readable `Diff` failures, compile-time and derivation-policy tests
- [HTTP APIs with tapir](http-api.md) — one configuration for the JSON codecs, the tapir `Schema` and the OpenAPI document

## Macro utilities

Not type-class derivation, but built on the same Hearth macro-agnostic API and cross-compiled the same way — these modules reimplement popular libraries from scratch (no dependency on the originals).

| Module | Reimplements | What it does |
|---|---|---|
| [kindlings-di](di.md) | macwire | Compile-time dependency injection — `wire`/`autowire`/`wiredInModule`, no reflection |
| [kindlings-di-cats](di-cats.md) | — | Cats-Effect `Resource`/`IO` wiring on top of `kindlings-di` |
| [kindlings-mock](mock.md) | ScalaMock | Compile-time mocks (`mock[T]`) with expectations, generated without reflection or bytecode |
| [kindlings-optics](optics.md) | quicklens | `obj.modify(_.a.b)` lenses — nested copy-with-modification, `.each`/`.at`/`.when`, reusable lenses. `.each` works over any `IsCollection`/`IsMap`/`IsOption` container (built-ins + cats `NonEmpty*` via `kindlings-cats-integration`) |
| [kindlings-parser](parser.md) | yacc / fastparse | BNF grammars compiled at compile time into LALR(1) parsers (plus a recursive-descent fast path for LL(1) grammars), with typed actions, conflict diagnostics and a stack-safe, resumable machine; [Cats Effect](parser-running.md#cats-effect) and [fs2](parser-running.md#fs2-streams) modules |

`kindlings-mock` is test-scope; the rest are cross-compiled for Scala 2.13 and 3 on JVM, Scala.js, and Scala Native —
except `kindlings-di-cats`, which is published for the JVM and Scala.js only.

## Extra

| Module | Description |
|---|---|
| [kindlings-jsoniter-json](jsoniter-json.md) | Minimal JSON AST with optics and `JsonValueCodec` for jsoniter-scala — no Circe/Cats dependencies |
| [kindlings-tapir-openapi-jsoniter](tapir-openapi-jsoniter.md) | Serialize tapir-generated OpenAPI (sttp-apispec model) to JSON with jsoniter — no Circe dependency. JVM + Scala.js |

## AI coding agents

Skills that teach coding agents (Claude Code, Codex, Cursor, GitHub Copilot, OpenCode, Gemini CLI, ...) how to use
Kindlings - module selection, configuration, gotchas, differences from the upstream libraries, migration, testing -
are published as the `kindlings` plugin of the [kubuszok/agent-skills](https://github.com/kubuszok/agent-skills)
marketplace. Writing your own macros with Hearth? Install the `hearth` plugin from the same marketplace.

!!! example "Claude Code"

    ```
    /plugin marketplace add kubuszok/agent-skills
    /plugin install kindlings@kubuszok
    ```

!!! example "Codex"

    ```bash
    codex plugin marketplace add kubuszok/agent-skills
    codex plugin add kindlings@kubuszok
    ```

!!! example "Other agents (OpenCode, Gemini CLI, Cursor, Copilot, ...)"

    ```bash
    npx skills add https://github.com/kubuszok/agent-skills/tree/master/skills/kindlings
    ```

The skills follow the Kindlings release they describe; see the
[agent-skills README](https://github.com/kubuszok/agent-skills#installation) for sharing the setup with your team
(`.claude/settings.json`) and for other installation methods.
