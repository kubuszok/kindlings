# Iron Integration

Automatic support for [Iron](https://github.com/Iltotore/iron) constrained types in all Kindlings derivation modules. Add the dependency and `A :| C` fields are handled transparently in Circe, Jsoniter, Avro, Cats, and every other module — no imports, no configuration.

**Scala 3 only** — Iron is a Scala 3-only library.

!!! tip "Constraints as validators in Tapir schemas / OpenAPI"
    Kindlings' Tapir schemas of Iron types have no validators of their own: import tapir-iron's schemas
    (`import sttp.tapir.codec.iron.given`) where the schema is derived, and the constraints are documented exactly as
    Tapir documents them — see [Tapir schemas](#tapir-schemas) and the Tapir guide's
    [validators section](tapir-schema-derivation.md#validators-for-refined-iron-neotype-and-scala-newtype-types).

## Installation

!!! example "sbt"

    ```scala
    libraryDependencies += "com.kubuszok" %% "kindlings-iron-integration" % "{{ kindlings_version() }}"
    ```

    Cross-platform (JVM / Scala.js / Scala Native):

    ```scala
    libraryDependencies += "com.kubuszok" %%% "kindlings-iron-integration" % "{{ kindlings_version() }}"
    ```

!!! example "Scala CLI"

    ```scala
    //> using dep com.kubuszok::kindlings-iron-integration:{{ kindlings_version() }}
    ```

!!! note
    You also need `iron` as a dependency:

    ```scala
    libraryDependencies += "io.github.iltotore" %%% "iron" % "{{ libraries.iron }}"
    ```

!!! tip "Using a coding agent?"

    Install the `kindlings` agent skills, so that the agent knows the module's API, configuration and gotchas. In
    Claude Code:

    ```
    /plugin marketplace add kubuszok/agent-skills
    /plugin install kindlings@kubuszok
    ```

    For Codex, Cursor, GitHub Copilot, OpenCode, Gemini CLI and others, see the
    [agent-skills README](https://github.com/kubuszok/agent-skills#installation).

## How it works

Iron types (`IronType[A, C]`, written as `A :| C`) are opaque types with an `<: A` upper bound. The integration registers an `IsValueType` provider that teaches all derivation modules how to unwrap and validate Iron-constrained types.

- **Encoding**: `A :| C` is unwrapped to `A` and encoded using `A`'s encoder.
- **Decoding**: The raw `A` value is decoded first, then validated using `RuntimeConstraint[A, C]`. If validation fails, decoding fails with an error.

`RuntimeConstraint` is Iron's non-inline validation mechanism, which makes it compatible with macro-generated code (where inline refinement methods cannot be called).

Like all Kindlings integration modules, the jar's presence on the classpath is sufficient — the macro extension system discovers the provider at compile time via SPI.

## Supported types

Any `A :| C` (i.e. `IronType[A, C]`) where:

- `A` is a type that the derivation module already knows how to handle (e.g. `Int`, `String`, `Double`)
- `C` is a constraint with a `RuntimeConstraint[A, C]` instance in scope (provided by the `iron` library for all standard constraints)

This includes all standard Iron constraints: `Positive`, `StrictlyNegative`, `Not[Empty]`, `MinLength[N]`, `Match[R]`, and user-defined constraints.

Iron's "new types" are supported too: `Key.T` (and an alias like `type Key = Key.T`) where
`object Key extends RefinedType[A, C]` or `object Key extends RefinedSubtype[A, C]`. They are unwrapped to `A` like
`A :| C`, and validated on decoding with the companion's `either` (which checks the companion's
`RuntimeConstraint[A, C]`). Both kinds work as case class fields and as map keys (e.g. `Map[Key, Int]` is a JSON object
keyed by the underlying `String`, and its tapir schema an open product).

## Tapir schemas

`kindlings-tapir-schema-derivation` derives the schema of an Iron type as the schema of its underlying type (Tapir on its
own cannot derive schemas for Iron types at all), without validators for the constraints. To have the constraints
documented as validators (`minimum`, `maxLength`, `pattern`, `minItems`, ... in OpenAPI), add
[tapir-iron](https://tapir.softwaremill.com/en/latest/endpoint/integrations.html#iron-integration) and import its schemas
where the schema is derived — Kindlings uses them like any other implicit `Schema`, and the result is the same as
Tapir's:

```scala
import sttp.tapir.codec.iron.given

val schema = KindlingsSchema.derived[Account].schema
```

A map keyed or valued by a `RefinedType` is named after the companion (e.g. `Map_UserName_Int` in OpenAPI, as tapir's
`Schema.schemaForMap[K, V]` names it), not after its opaque `T` (which would give every such map the name `Map_T_...`).

Decoding with `kindlings-jsoniter-derivation` reports a missing refined field (e.g. `List[String] :| MinLength[1]`) as a
missing required field, where jsoniter-scala's `JsonCodecMaker` with iron-jsoniter decodes it as `null`.

## Example

??? example "Case class with Iron-constrained fields (Circe)"

    ```scala
    //> using scala {{ scala.3 }}
    //> using dep com.kubuszok::kindlings-circe-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-iron-integration:{{ kindlings_version() }}
    //> using dep io.github.iltotore::iron:{{ libraries.iron }}
    //> using dep io.circe::circe-parser:{{ libraries.circe }}

    import hearth.kindlings.circederivation._
    import io.circe._
    import io.github.iltotore.iron._
    import io.github.iltotore.iron.constraint.all._

    case class Product(
      name: String :| Not[Empty],
      price: Double :| Positive,
      quantity: Int :| Positive
    )

    val product = Product("widget".refine, 9.99.refine, 5.refine)
    println(KindlingsEncoder.encode(product).noSpaces)
    // expected output:
    // {"name":"widget","price":9.99,"quantity":5}

    val decoded = io.circe.parser.parse("""{"name":"","price":9.99,"quantity":5}""")
      .flatMap(KindlingsDecoder.decode[Product](_))
    println(decoded.isLeft)
    // expected output:
    // true
    ```

??? example "Works with any derivation module"

    The same Iron types work transparently with Jsoniter, Avro, YAML, and every other module:

    ```scala
    //> using scala {{ scala.3 }}
    //> using dep com.kubuszok::kindlings-jsoniter-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-iron-integration:{{ kindlings_version() }}
    //> using dep io.github.iltotore::iron:{{ libraries.iron }}

    import hearth.kindlings.jsoniterderivation._
    import com.github.plokhotnyuk.jsoniter_scala.core._
    import io.github.iltotore.iron._
    import io.github.iltotore.iron.constraint.all._

    case class Measurement(
      value: Double :| Positive,
      unit: String
    )

    val codec = KindlingsJsonValueCodec.derived[Measurement]
    val json = writeToString(Measurement(42.0.refine, "kg"))(codec)
    println(json)
    // expected output:
    // {"value":42.0,"unit":"kg"}
    ```

## Comparison with Refined

Both Refined and Iron provide compile-time-validated wrapper types. The key differences for Kindlings users:

| | Refined | Iron |
|---|---------|------|
| Scala versions | 2.13 and 3 | 3 only |
| Kindlings module | `kindlings-refined-integration` | `kindlings-iron-integration` |
| Validation mechanism | `refineV[P]` | `RuntimeConstraint[A, C]` |
| Representation (Scala 3) | Opaque type | Opaque type |

Both integrations work identically from the user's perspective: add the dependency, and constrained types are handled automatically in all derivation modules.
