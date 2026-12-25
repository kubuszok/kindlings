# Jsoniter Scala Derivation

Drop-in replacement for `jsoniter-scala-macros` `JsonCodecMaker` — derives `JsonValueCodec`, `JsonCodec`, and `JsonKeyCodec` for case classes, sealed traits, Scala 3 enums, Java enums, and more.

## Installation

!!! example "sbt"

    ```scala
    libraryDependencies += "com.kubuszok" %% "kindlings-jsoniter-derivation" % "{{ kindlings_version() }}"
    ```

    Cross-platform (JVM / Scala.js / Scala Native):

    ```scala
    libraryDependencies += "com.kubuszok" %%% "kindlings-jsoniter-derivation" % "{{ kindlings_version() }}"
    ```

!!! example "Scala CLI"

    ```scala
    //> using dep com.kubuszok::kindlings-jsoniter-derivation:{{ kindlings_version() }}
    ```

!!! note
    You also need `jsoniter-scala-core` as a runtime dependency:

    ```scala
    libraryDependencies += "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-core" % "{{ libraries.jsoniterScala }}"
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

## Quick start

??? example "Encoding and decoding with JsonValueCodec"

    ```scala
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::kindlings-jsoniter-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-fast-show-pretty:{{ kindlings_version() }}
    //> using dep com.github.plokhotnyuk.jsoniter-scala::jsoniter-scala-core:{{ libraries.jsoniterScala }}

    import hearth.kindlings.jsoniterderivation._
    import hearth.kindlings.fastshowpretty._
    import com.github.plokhotnyuk.jsoniter_scala.core._

    case class Person(name: String, age: Int)

    implicit val codec: JsonValueCodec[Person] = KindlingsJsonValueCodec.derived[Person]

    val bytes = writeToArray(Person("Alice", 30))
    println(new String(bytes))
    // expected output:
    // {"name":"Alice","age":30}

    val person = readFromArray[Person]("""{"name":"Bob","age":25}""".getBytes)
    println(FastShowPretty.render(person, RenderConfig.Default))
    // expected output:
    // Person(
    //   name = "Bob",
    //   age = 25
    // )
    ```

## API

### Derivation methods

| Method | Returns | Description |
|--------|---------|-------------|
| `KindlingsJsonValueCodec.derived[A]` | `KindlingsJsonValueCodec[A]` | Sanely-automatic codec (given/implicit, also usable as semi-automatic) |
| `KindlingsJsonValueCodec.writeToString[A](value)` | `String` | Inline encoding |
| `KindlingsJsonValueCodec.readFromString[A](json)` | `Either[JsonReaderException, A]` | Inline decoding |
| `KindlingsJsonCodec.derived[A]` | `KindlingsJsonCodec[A]` | Sanely-automatic combined value + key codec (given/implicit, also usable as semi-automatic) |
| `KindlingsJsonCodec.deriveKeyCodec[A]` | `JsonKeyCodec[A]` | Key codec (for map keys) |

All methods take an implicit/using `JsoniterConfig` parameter (defaults to `JsoniterConfig.default`).

### Syntax extensions

`import hearth.kindlings.jsoniterderivation.syntax._` (Scala 3: `syntax.*`) adds the inline encoding/decoding as
extension methods, on Scala 2.13 and Scala 3:

| Extension | Returns | Description |
|-----------|---------|-------------|
| `value.toJsonString` | `String` | Like `KindlingsJsonValueCodec.writeToString(value)` |
| `json.fromJsonString[A]` | `Either[JsonReaderException, A]` | Like `KindlingsJsonValueCodec.readFromString[A](json)` |

```scala
import hearth.kindlings.jsoniterderivation.syntax._

Person("Alice", 30).toJsonString                        // {"name":"Alice","age":30}
"""{"name":"Bob","age":25}""".fromJsonString[Person]  // Right(Person(Bob,25))
```

### Mapping codecs

`import hearth.kindlings.jsoniterderivation.JsonValueCodecExtensions._` adds two methods to any `JsonValueCodec[A]`
for building a codec of another type from it:

| Method | Description |
|--------|-------------|
| `codec.map[B](f: A => B)(g: B => A)` | Decode with `f`, encode with `g` |
| `codec.mapDecode[B](f: A => Either[String, B])(g: B => A)` | Like `map`, but a `Left(message)` from `f` fails decoding with a `JsonReaderException` carrying that message |

```scala
import hearth.kindlings.jsoniterderivation.JsonValueCodecExtensions._

final case class Email(value: String)

implicit val emailCodec: JsonValueCodec[Email] =
  KindlingsJsonValueCodec.derived[String].mapDecode { s =>
    if (s.contains("@")) Right(Email(s)) else Left(s"invalid email: $s")
  }(_.value)
```

## Configuration

```scala
import hearth.kindlings.jsoniterderivation._

implicit val config: JsoniterConfig = JsoniterConfig.default
  .withSnakeCaseFieldNames
  .withDiscriminator("type")
  .withSkipUnexpectedFields(true)
```

| Builder method | Description |
|---------------|-------------|
| `withSnakeCaseFieldNames` | `fieldName` → `field_name` (jsoniter-scala's `enforce_snake_case`: `HTTPServer` → `http_server`, `field1` → `field_1`) |
| `withKebabCaseFieldNames` | `fieldName` → `field-name` (`enforce-kebab-case`) |
| `withPascalCaseFieldNames` | `fieldName` → `FieldName` (`EnforcePascalCase`) |
| `withScreamingSnakeCaseFieldNames` | `fieldName` → `FIELD_NAME` |
| `withFieldNameMapper(f)` | Custom field name transform. As in jsoniter-scala, `f` may be a partial function (`withFieldNameMapper { case "a" => "b" }`): names it is not defined at stay unchanged |
| `withSnakeCaseAdtLeafClassNames` | ADT subtype simple name → `snake_case` |
| `withKebabCaseAdtLeafClassNames` | ADT subtype simple name → `kebab-case` |
| `withAdtLeafClassNameMapper(f)` | Custom ADT subtype name transform. As in jsoniter-scala, `f` receives the **fully-qualified** name (`pkg.Outer.Leaf`); the default is `JsoniterConfig.simpleClassName`. Not applied to Java enums, `Enumeration`s and `@named` leaves. May be a partial function |
| `withDiscriminator(field)` | ADT discriminator field name |
| `withDiscriminatorFieldName(opt)` | jsoniter-scala's builder: `Some(field)` or `None` (wrapper-style ADTs) |
| `withRequireDiscriminatorFirst(false)` | Accept the discriminator anywhere in the object (default `true`: it must be the first key, `expected key: "type"` otherwise). As in jsoniter-scala, the decoder marks the object start, finds the discriminator and re-reads the object |
| `withSkipUnexpectedFields(skip)` | Skip unexpected JSON fields |
| `withEnumAsStrings` | Encode ADTs whose leaves are all case objects (sealed traits, Scala 3 enums) as JSON strings **also with a discriminator** (without one they are strings anyway, see below). Kindlings-only |
| `withMapAsArray` | Encode maps as arrays of key-value pairs |
| `withStringified` | Encode numbers and booleans (also `BitSet` values) as JSON strings, as jsoniter-scala's `isStringified`: from the root value down to the first case class / ADT (top-level values, collection elements, map values, `Option` contents, tuple elements). It never applies to case class fields: those are stringified only by their own `@stringified` |
| `withDecodingOnly` | Derive only decoder |
| `withEncodingOnly` | Derive only encoder |
| `withCirceLikeObjectEncoding` | Without a discriminator, encode case objects as `{"Leaf":{}}` instead of `"Leaf"` (cannot be combined with `withDiscriminator`) |
| `withTransientDefault` | Skip fields equal to their default value during encoding (arrays are compared by contents) |
| `withTransientEmpty` | Skip empty collections, maps and arrays (also `IArray`) during encoding; empty strings are still written |
| `withTransientNone` | Skip `None` fields during encoding |
| `withRequireCollectionFields` | Fail if a collection/map field without a default value is missing (instead of decoding it as empty) |
| `withRequireDefaultFields` | Fail if field with default is missing (`Option` fields still decode as `None`). As in jsoniter-scala, a field's decoder then gets its type's `nullValue` instead of the field's default value: `null` and `[]`/`{}` decode as for a field without a default |
| `withCheckFieldDuplication` | Fail on duplicate JSON field names |
| `withBigDecimalPrecision(n)` | Precision decoded `BigDecimal`s are rounded to (`HALF_EVEN`, default `34` = decimal128) |
| `withBigDecimalScaleLimit(n)` | Decoded `BigDecimal` scale limit (exclusive, as in jsoniter-scala's reader) |
| `withBigDecimalDigitsLimit(n)` | Decoded `BigDecimal` digits limit (exclusive, as in jsoniter-scala's reader) |
| `withBigIntDigitsLimit(n)` | Decoded `BigInt` digits limit (default `308`, as in jsoniter-scala) |
| `withMapMaxInsertNumber(n)` | Max map entries |
| `withSetMaxInsertNumber(n)` | Max number of elements of decoded sets, checked after every insert (`0` rejects any element; other collections and bit sets are not limited). As in jsoniter-scala, it no longer caps `List`/`Vector`/... sizes (Kindlings 0.3.3 applied it to every collection), and its error is jsoniter-scala's `too many set inserts` |
| `withBitSetValueLimit(n)` | Max value allowed in a `BitSet` (DoS protection, default `1024`) |
| `withUseScalaEnumValueId` | Use enum value id for Scala enumerations |
| `withJavaEnumValueNameMapper(f)` | Custom transform for Java enum value names (may be a partial function) |
| `withSkipNestedOptionValues` | For `Option[Option[A]]`: `null` decodes as `Some(None)` (and `Some(None)` is written as `null`), so with `withTransientNone` an absent field (`None`) and `null` (`Some(None)`) round-trip. Without it, as in jsoniter-scala, an `Option` nested in an `Option` is encoded as the ADT `Option` (see below) |
| `withAlwaysEmitDiscriminator` | Codecs of ADT leaf classes / case objects (e.g. `derived[Leaf]`) also write the discriminator configured with `withDiscriminator`; their decoders accept it but do not require it |
| `withInlineOneValueClasses` | Inline classes with one (non-transient) field to their wrapped value, also as map keys; transient parameters get their defaults (also with a config only known at runtime, where one-value-class map keys are always inlined) |
| `withEmptyCollectionsAsEmpty` | **Deprecated since 0.4.3**, use `withUseDefaultForNullOrEmpty(false)`. An explicit empty array/object (`[]`/`{}`) for a collection/map field with a default value decodes as an empty collection/map instead of the default (see [Missing fields](#missing-fields)). Kindlings-only; `withEmptyCollectionsAsDefault(true)` restores jsoniter-scala's behaviour, the default. `withUseDefaultForNullOrEmpty(false)` does the same and more (also for `null` of `Option` and collection fields) |
| `withUseDefaultForNullOrEmpty(false)` | jsoniter-scala's `useDefaultForNullOrEmpty` (default `true`): when `false`, the default value of an `Option` or collection/map field is used only when the field is missing - a JSON `null` is `None` / an empty collection and `[]`/`{}` an empty collection (see [Missing fields](#missing-fields)) |
| `withAllowNullForCollections(false)` | jsoniter-scala's `allowNullForCollections` (default `true`): when `false`, a JSON `null` of a collection, map, array or bit set is rejected (`expected '['` / `expected '{'`), also for a field with a default value |
| `withAllowStringifiedNumbers` | jsoniter-scala's `allowStringifiedNumbers`: numbers (also boxed, `BigInt`, `BigDecimal`, numeric literal types and bit set values) are read from JSON numbers and from JSON strings (`1` and `"1"`); writing does not change |
| `withAllowDecimalNotationForIntegers` | jsoniter-scala's `allowDecimalNotationForIntegers`: `Byte`, `Short`, `Int`, `Long` and `BigInt` are also read from numbers with a fraction or an exponent when they are whole numbers in range (`1.0`, `1e0`, `300e-2`); `3.5` is `illegal number`, `128.0` for a `Byte` `value is too large for byte`. Such integers are read as any number and boxed, so decoding is slower |
| `withDistinguishNullAndMissingNestedOptions(false)` | jsoniter-scala's `distinguishNullAndMissingNestedOptions` (default `true`): with `withSkipNestedOptionValues`, a JSON `null` of an `Option[Option[A]]` decodes as `None` (like a missing field) instead of `Some(None)` |
| `withDeriveNestedClasses(false)` | jsoniter-scala's `deriveNestedClasses` (default `true`): when `false`, nested classes, objects, sealed types, enums and value classes need implicit codecs (as circe's semi-automatic derivation), a compile-time error names the first one without (`No implicit 'JsonValueCodec' defined for ...`). The derived type itself (and its recursive references), the cases of a derived sealed type, `Option`s, collections, tuples, named tuples and opaque types are still derived. Only with a config known at compile time (see [Compile-time and runtime configs](#compile-time-and-runtime-configs)) |
| `withTransientNull` | Skip fields of nullable types (Scala 3 `T \| Null`) holding `null` during encoding, as in jsoniter-scala. No effect on other fields (a `null` `String` field still fails to encode) and on Scala 2 |
| `withScalaTransientSupport` | Treat `scala.transient` like `@transientField` (also with a config only known at runtime: then the codec checks the flag) |
| `withDecodingOnly` / `withEncodingOnly` | The other direction throws `NotImplementedError` ("an implementation is missing"), as in jsoniter-scala |

Name mapper helpers with jsoniter-scala's names and semantics live in `JsoniterConfig`: `simpleClassName`,
`enforceCamelCase`, `EnforcePascalCase`, `enforce_snake_case`, `enforce_snake_case2`, `` `enforce-kebab-case` ``,
`` `enforce-kebab-case2` `` and `screamingSnakeCase`. Partial-function mappers are supported by the `with*Mapper`
builders (not by the `JsoniterConfig(...)` constructor), also as literals written inside the config argument of
`derived(...)`.

Presets equivalent to jsoniter-scala's `JsonCodecMaker.makeXxx[A]` entry points (upstream's defaults, see
`jsoniterScalaDefaults`, plus each entry point's settings): `JsoniterConfig.makeWithoutDiscriminator`,
`makeWithRequiredCollectionFields`, `makeWithRequiredCollectionFieldsAndNameAsDiscriminatorFieldName`,
`makeWithRequiredDefaultFields`, `makeWithSkipNestedOptionValues`, `makeCirceLike`, `makeCirceLikeSnakeCased`,
`makeOpenapiLike`, `makeOpenapiLike(discriminatorFieldName)`, `makeOpenapiLike(discriminatorFieldName, mapper)` (the
mapper receives simple class names) and `makeOpenapiLikeWithoutDiscriminator`:
`KindlingsJsonValueCodec.derived[A](JsoniterConfig.makeCirceLike)` is upstream's `JsonCodecMaker.makeCirceLike[A]`.
As in jsoniter-scala 2.43+, `makeCirceLike` and `makeCirceLikeSnakeCased` decode like circe's default derivation:
required collection fields and fields with default values (`requireCollectionFields`, `requireDefaultFields`), no
duplicate-key check (the last value wins), `skipNestedOptionValues` with `null` and a missing field both `None`
(`withDistinguishNullAndMissingNestedOptions(false)`), `null` collections rejected
(`withAllowNullForCollections(false)`), defaults only for missing fields (`withUseDefaultForNullOrEmpty(false)`), and
numbers also from strings and integers also in decimal notation (`withAllowStringifiedNumbers`,
`withAllowDecimalNotationForIntegers`).

jsoniter-scala's checks of contradictory settings - `decodingOnly` with `encodingOnly`, `requireCollectionFields` with
`transientEmpty`, `requireDefaultFields` with `transientDefault`, `circeLikeObjectEncoding` with a discriminator,
`alwaysEmitDiscriminator` without one - are compile-time errors with a config known at compile time, and with a config
only known at runtime the codec throws `IllegalArgumentException` with the same message when it is created (or, for
`writeToString`/`readFromString`, when it is used). Duplicated JSON keys of a case class (also with the discriminator,
when the codec writes it: through the sealed parent or with `withAlwaysEmitDiscriminator`) and duplicated discriminator
values are compile-time errors with a config known at compile time.

## ADTs, enums and tuples

As in jsoniter-scala:

| Value | Without a discriminator (default) | With `withDiscriminator("type")` |
|-------|-----------------------------------|----------------------------------|
| case class leaf | `{"Leaf":{"a":1}}` | `{"type":"Leaf","a":1}` |
| case object / parameterless Scala 3 enum case | `"Leaf"` (`{"Leaf":{}}` with `withCirceLikeObjectEncoding`) | `{"type":"Leaf"}` (`"Leaf"` with `withEnumAsStrings` if all leaves are objects) |
| Java enum value | `"VALUE"` (`javaEnumValueNameMapper`) | `"VALUE"` |
| `scala.Enumeration` value | its `toString` (`Value("A")` is `"A"`), the id with `withUseScalaEnumValueId` | the same |
| tuple `(1, "a")` (also generic tuples and arity > 22 on Scala 3) | `[1,"a"]` | `[1,"a"]` |
| named tuple `(i = 1, s = "a")` | `{"i":1,"s":"a"}` | `{"i":1,"s":"a"}` |

Decoding also accepts `{"Leaf":{}}` (and `{"Leaf":null}`, the content of the object is not read) for a case object
without a discriminator (a Kindlings superset). The same names
are used for enum map keys.

As in jsoniter-scala, the values of a `scala.Enumeration` are looked up among the values the enumeration has at
runtime (by name or by id), so they do not have to be public `val`s: private, lazy and mutable ones, values created by
a method (`def extra(name: String) = Value(nextId, name)`) and values added after the codec was created are written
and read too. A codec derived for a case object itself (`derived[Leaf.type]`) reads any JSON object - and `null` - as
the object, which is also its `nullValue`. `@named("X")` on a leaf class, case object or Scala 3 enum case overrides its name (not
mapped).

As in jsoniter-scala, ADT leaves may also be plain (non-case) classes and objects, and a non-abstract sealed class is
one of its own leaves (`sealed class A; case class B(n: Int) extends A` encodes `new A()` as `{"type":"A"}`). With a
discriminator, a user-provided `JsonValueCodec` of a leaf encodes and decodes the whole leaf object (it has to write
the discriminator itself, if wanted). A non-abstract sealed class nested in another sealed type has to be a case class
(then it is a leaf too), otherwise it has to be made abstract.

Nested sealed traits are flattened: with `sealed trait Animal` and `sealed trait Bird extends Animal`, the subtypes of
`Bird` are leaves of `Animal`. As in jsoniter-scala, a `JsonValueCodec[Bird]` that you provide is ignored when the codec
of `Animal` is derived, only codecs of the leaves are used (other modules: [nested sealed traits with their own instances](custom-integrations.md#instances-of-nested-sealed-traits)).

An `Option` nested directly in an `Option` (without `withSkipNestedOptionValues`) is encoded as jsoniter-scala encodes
it - as the ADT `Option` with the leaves `Some` (field `value`) and `None` - so `Some(None)` survives a round-trip:
`Some(Some(1))` is `{"type":"Some","value":1}` with a discriminator and `{"Some":{"value":1}}` without one, `Some(None)`
is `{"type":"None"}` / `"None"` (`{"None":{}}` with `withCirceLikeObjectEncoding`). The outer `Option` is `null` /
absent as usual.

Unknown names fail with jsoniter-scala's errors: `illegal discriminator` (also for an unknown string of an ADT of case
objects), `illegal value of discriminator field "type"`, `illegal enum value "X"` (Java enums and `Enumeration`s);
unexpected keys with `unexpected field "x"` (with any config).

Literal types (`"VVV"`, `true`, `'1'`, `2`, `3L`, `4.0f`, `5.0`) are written as their value and checked when read
(`expected value: 2`), also as map keys (`expected key: "2"`), and as case class fields, on Scala 2 and Scala 3.

## Missing fields

Decoding treats a field that is absent from the JSON object the same way as jsoniter-scala's `JsonCodecMaker.make`,
whatever the `transient*` settings (those only control what is *written*):

| Field | Absent from the JSON object |
|-------|-----------------------------|
| has a default value | the default value (fails with `withRequireDefaultFields`) |
| `Option[A]` (no default) | `None` (never required) |
| collection or map (no default) | an empty one (fails with `withRequireCollectionFields`) |
| anything else | fails with `JsonReaderException`: `missing required field "<json name>"` |

An explicit `null` is not the same as an absent field. As in jsoniter-scala:

| Field | JSON `null` |
|-------|-------------|
| `Option[A]` | `None` (`Some(None)` for `Option[Option[A]]` with `withSkipNestedOptionValues`, unless `withDistinguishNullAndMissingNestedOptions(false)`) |
| collection or map (no default) | an empty one (also with `withRequireCollectionFields`); rejected with `withAllowNullForCollections(false)` |
| reference type with a default value (`String`, `BigInt`, collection, case class, `Option`, ...) | the default value (for `Option` and collection fields not with `withUseDefaultForNullOrEmpty(false)`: then `None` / an empty collection; collections are rejected with `withAllowNullForCollections(false)`; for `Option[Option[A]]` not with `withSkipNestedOptionValues` unless `withDistinguishNullAndMissingNestedOptions(false)`: then `Some(None)`) |
| Scala 3 nullable type `T \| Null` | `null` (also when absent: such fields are never required) |
| primitive or value class (`Int`, ...), or reference type without a default | fails with `JsonReaderException` |

As in jsoniter-scala, a codec's `nullValue` is `None` for `Option`s, an empty collection/map/array/bit set, zero for
primitives and their boxes, and `null` otherwise; a top-level JSON `null` decodes as the `default` argument of
`decodeValue` (readers pass `nullValue`) when it is not `null`, so a top-level `null` is an empty collection/map for
collection and map codecs and an error for case classes.

A field with a default value is decoded as jsoniter-scala does, with that default as the `default` argument of its
decoder: an empty JSON array/object (`[]`/`{}`) for a collection or map field with a default value is that default
(`"l":[]` decodes `l: List[Int] = List(0)` as `List(0)`; see below for `withUseDefaultForNullOrEmpty(false)`), and a
user-provided `JsonValueCodec` of a field receives the field's default value (its `nullValue` for a field without one) as
`default` and decides itself what a JSON `null` is (with `withUseDefaultForNullOrEmpty(false)` an `Option` or collection
field's codec gets its `nullValue`). Defaults are not passed with `withRequireDefaultFields` (as in jsoniter-scala: then
`"l":[]` is `Nil`, and `"s":null` for `s: String = "x"` is rejected). A default that depends on preceding parameter
lists is applied after the object is read, as in jsoniter-scala 2.44+: for a missing field, and also for a JSON `null`
of a reference-typed field and for `[]` of a collection field (`None`/`[]` of `Option`/collection fields only with
`useDefaultForNullOrEmpty`, the default). With `checkFieldDuplication = false` the last value of a repeated key wins
(also a repeated `null`), as in jsoniter-scala 2.44+. One difference: jsoniter-scala's error for a value of another
JSON type in a field with a default value says `or null` (`expected '{' or null`), which Kindlings' does not
(`expected '{'`).

When the config is known at compile time, a default value which does not depend on other parameters is evaluated on
every decode, also when the field is present (as in jsoniter-scala, which starts each field with its default). Keep
default expressions free of side effects. With a runtime config, a default is evaluated only when the field is absent.

| Collection or map field with a non-empty default value | `[]` / `{}` | JSON `null` | absent |
|--------------------------------------------------------|-------------|-------------|--------|
| default config (as jsoniter-scala) | the default value | the default value | the default value |
| `withEmptyCollectionsAsEmpty` (deprecated) | an empty collection/map | the default value | the default value |
| `withUseDefaultForNullOrEmpty(false)` | an empty collection/map | an empty collection/map | the default value |
| `withAllowNullForCollections(false)` | the default value | rejected (`expected '['`) | the default value |
| both of the above (as `makeCirceLike`) | an empty collection/map | rejected (`expected '['`) | the default value |

!!! warning "Round-trips under Kindlings' write-everything defaults"

    Kindlings writes every field by default (`transientDefault` and `transientEmpty` are off, unlike jsoniter-scala's
    `make`), so `case class C(xs: List[Int] = List(1))` encodes `C(Nil)` as `{"xs":[]}` - which the default config
    decodes as `C(List(1))`, as jsoniter-scala does. If you write every field (or come from circe, where `[]` is always
    an empty collection) and need such values to round-trip, use `withUseDefaultForNullOrEmpty(false)` (jsoniter-scala's
    option, which also keeps a `null` written for a `None` field as `None`). The older Kindlings-only
    `withEmptyCollectionsAsEmpty` (only for `[]`/`{}`) is deprecated in its favour. (`withTransientEmpty` does not help: it omits the empty
    collection, and an absent field is decoded as the default too.)

A case class without fields (or with only `@transientField` fields) skips unknown keys like any other case class (and
rejects them with `withSkipUnexpectedFields(false)`). Case objects skip the content of their JSON object.

## Map keys

Map keys are written as JSON object keys for `String`, the primitives and their boxed versions, `BigInt`, `BigDecimal`,
`UUID`, the `java.time` types (`Instant`, `LocalDate`, `Duration`, ...), value classes and opaque types over those,
enumerations of case objects, and any type with an implicit `JsonKeyCodec`. Other key types need `withMapAsArray`
(`[[key, value], ...]`); with a config known at compile time, using one without `withMapAsArray` is a compile-time error.

## Compile-time and runtime configs

The config is evaluated at compile time when possible, and then the codec has no runtime config checks. That is the
case for `JsoniterConfig.default`, `JsoniterConfig.jsoniterScalaDefaults`, a config passed explicitly
(`KindlingsJsonValueCodec.derived[A](JsoniterConfig.default.withX)` on Scala 2.13, `derived[A](using ...)` on Scala 3)
and a local `implicit val`/`given` or a `val` of an `object` (or a `final val`) initialized with such an expression. Configs read from a `var`, from an overridable (non-final) class/trait `val`, or computed from runtime
values are only known at runtime: the codec then checks the config when it runs, with the same behaviour (the keys
its `fieldNameMapper` gives are computed once per codec instance, on first use, not on every decode). So that the
result never depends on the incremental-compilation state, members of classes/objects of the module being compiled are
not evaluated by reflection: the `val`s of its objects are followed to their right-hand side when the compiler keeps
it - on Scala 3 with `-Yretain-trees`, on Scala 2 when the object is in a file type-checked earlier in the same
compilation run (sbt passes the files sorted by path) - and are runtime configs otherwise. Only `withDeriveNestedClasses(false)` (and `withScalaTransientSupport`'s choice
of fields for some types) need a config known at compile time: a runtime config cannot change which codecs are derived,
so with one nested classes are always derived.

## Other notes

- `Unit` is written as `{}` and read from `{}` or `null` (jsoniter-scala has no `Unit` codec).
- As in jsoniter-scala, a class is encoded as the JSON object of the parameters of its primary constructor: case
  classes and non-abstract plain classes (`class C(val id: Int, var name: String)`), with all parameter lists
  (`case class C(i: Int)(val l: Long)` is `{"i":1,"l":2}`). Defaults of later parameter lists may depend on preceding
  parameters (they are computed from the decoded values, and compared with the encoded instance's values for
  `withTransientDefault`).
- Constructor parameters without a public accessor (`class C(a: Int)`, `case class S(private val token: String)`,
  `case class C(i: Int)(l: Long)`) are a compile-time error with jsoniter-scala's message
  (`'a' parameter of 'C' should be defined as 'val' or 'var' in the primary constructor.`): the codec could not write
  what it requires when reading. Make them public `val`s/`var`s or mark them `@transientField` (with a default value).
- With `withTransientEmpty`, `Iterator` fields are checked with `hasNext` (not consumed).
- `scala.collection.immutable.::` (a non-empty `List`) is a JSON array that must not be empty (`expected non-empty JSON
  array`); its fields are always required (an empty one does not exist), and `[]`/`null` of one with a default value is
  the default, as in jsoniter-scala.
- Recursive tuples and named tuples behind local type aliases (`type R = (value: Int, next: Option[R])`) are supported,
  as in jsoniter-scala (where they need `allowRecursiveTypes`); `transientNone`/`transientEmpty` apply to the fields of
  named tuples as to those of case classes.
- A Scala 3 `T | Null` field holding `null` is written as `null` without `withTransientNull` (jsoniter-scala's codec
  throws a `NullPointerException` then).
- With `withEncodingOnly`, the codec's `nullValue` throws `NotImplementedError` too (it is a part of decoding), as in
  jsoniter-scala.
- A user-provided implicit `JsonKeyCodec` takes precedence over the built-in key types, also for `String` keys.
- A user-provided **generic** codec is used for a field also when the codecs it needs have to be derived:
  with `implicit def codec[A](implicit a: JsonValueCodec[A]): JsonValueCodec[Page[A]]` in `Page`'s companion, a field
  `Page[Item]` (or `Page[Int]`: jsoniter-scala has no implicit codecs of built-in types) uses it, with a codec of
  `Item` derived by Kindlings (a value of the derived codec; one that only encodes for the encoder and one that only
  decodes for the decoder, so the user's codec must not decode with the codec it got while encoding). Recursive types
  work (`case class Tree(children: Page[Tree])`). Before, such a field was silently derived structurally. Not completed
  (derived structurally, as before): codecs of other type classes or of types that are not type arguments of the field's
  type, and types that are not case classes, case objects, sealed hierarchies or enums; put the nested codecs in scope
  as values for those (`implicit val item: JsonValueCodec[Item] = KindlingsJsonValueCodec.derived[Item]`). See
  [Instances you provide](circe-derivation.md#instances-you-provide) for the details, which are shared.
- If the search for a codec fails because the macro of a candidate throws an exception, the derivation fails with the
  reason (Scala 3; Scala 2 reports the exception itself) instead of deriving the type structurally.

## Annotations

| Annotation | Description |
|-----------|-------------|
| `@fieldName("json_name")` | Override JSON field name (`@named("json_name")` on a field does the same, as in jsoniter-scala) |
| `@transientField` | Exclude field from codec (must have default) |
| `@stringified` | Encode the numbers and booleans of this field as strings (also inside `Option`s, collections, map values and tuples; no effect on strings) |
| `@named("X")` | Override the name of an ADT leaf (case class, case object, Scala 3 enum case); on a field, its JSON name |

## Usage examples

??? example "Sealed trait with discriminator"

    ```scala
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::kindlings-jsoniter-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-fast-show-pretty:{{ kindlings_version() }}
    //> using dep com.github.plokhotnyuk.jsoniter-scala::jsoniter-scala-core:{{ libraries.jsoniterScala }}

    import hearth.kindlings.jsoniterderivation._
    import hearth.kindlings.fastshowpretty._
    import com.github.plokhotnyuk.jsoniter_scala.core._

    sealed trait Shape
    case class Circle(radius: Double) extends Shape
    case class Rectangle(width: Double, height: Double) extends Shape

    implicit val config: JsoniterConfig = JsoniterConfig.default
      .withDiscriminator("type")

    implicit val codec: JsonValueCodec[Shape] = KindlingsJsonValueCodec.derived[Shape]

    println(writeToString[Shape](Circle(5.0)))
    // expected output:
    // {"type":"Circle","radius":5.0}

    val decoded: Shape = readFromString[Shape]("""{"type":"Rectangle","width":3,"height":4}""")
    println(FastShowPretty.render(decoded, RenderConfig.Default))
    // expected output:
    // (Rectangle(
    //     width = 3.0d,
    //     height = 4.0d
    //   )): Shape
    ```

??? example "Transient fields and defaults"

    ```scala
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::kindlings-jsoniter-derivation:{{ kindlings_version() }}
    //> using dep com.kubuszok::kindlings-fast-show-pretty:{{ kindlings_version() }}
    //> using dep com.github.plokhotnyuk.jsoniter-scala::jsoniter-scala-core:{{ libraries.jsoniterScala }}

    import hearth.kindlings.jsoniterderivation._
    import hearth.kindlings.fastshowpretty._
    import com.github.plokhotnyuk.jsoniter_scala.core._

    implicit val config: JsoniterConfig = JsoniterConfig.default
      .withTransientDefault
      .withTransientNone

    case class Settings(
      host: String,
      port: Int = 8080,
      debug: Option[Boolean] = None
    )

    implicit val codec: JsonValueCodec[Settings] = KindlingsJsonValueCodec.derived[Settings]

    // Default and None fields are omitted
    println(writeToString(Settings("localhost")))
    // expected output:
    // {"host":"localhost"}

    // Missing fields use defaults
    println(FastShowPretty.render(readFromString[Settings]("""{"host":"example.com"}"""), RenderConfig.Default))
    // expected output:
    // Settings(
    //   host = "example.com",
    //   port = 8080,
    //   debug = None
    // )
    ```

## Debugging

Import the debug package to log the derivation process at compile time:

```scala
import hearth.kindlings.jsoniterderivation.debug._
```

Or enable project-wide via scalac option:

```scala
// build.sbt
scalacOptions += "-Xmacro-settings:jsoniterDerivation.logDerivation=true"
```

## Comparison with jsoniter-scala macros

### Feature differences

| Feature | jsoniter-scala macros | Kindlings |
|---------|----------------------|-----------|
| Same API on Scala 2.13 and 3 | Partial (different compile deps) | Yes |
| Sanely-automatic derivation | No | Yes |
| Inline encoding/decoding | No | Yes (`writeToString`, `readFromString`) |
| Recursive types | Needs workarounds | Just works |
| Named tuples | Yes | Yes |
| Opaque types | Yes | Yes |
| Scala 3 enums | Yes | Yes |
| Java enums | Yes | Yes |
| `make[A]` convenience factory | Yes | `KindlingsJsonValueCodec.derived[A]`; the `makeXxx` variants as `JsoniterConfig.makeXxx` presets |

### Benchmarks

All values in ops/s (higher is better). Measured on macOS, JVM temurin 17.

!!! note
    Kindlings matches jsoniter-scala's own macros: reads land at 0.96–1.04x and writes at 0.91–1.02x of the hand-tuned reference. The only consistent gap is SimpleADT write (0.91x on 2.13, 0.92x on 3).

#### Write

| Type | Scala | Kindlings semi | Kindlings auto | Original semi | vs original |
|------|-------|---------------|---------------|--------------|------------|
| SimpleCC | 2.13 | 61.1M | 59.3M | 60.8M | **~tied** |
| SimpleCC | 3 | 63.6M | 63.9M | 63.8M | **~tied** |
| Person | 2.13 | 4.8M | 4.7M | 4.7M | **~tied** |
| Person | 3 | 5.5M | 5.4M | 5.4M | **~tied** |
| Event | 2.13 | 4.5M | 4.5M | 4.3M | **~tied** |
| Event | 3 | 4.8M | 4.8M | 4.9M | **~tied** |

#### Read

| Type | Scala | Kindlings semi | Kindlings auto | Original semi | vs original |
|------|-------|---------------|---------------|--------------|------------|
| SimpleCC | 2.13 | 36.4M | 35.8M | 35.5M | **~tied** |
| SimpleCC | 3 | 36.4M | 36.4M | 35.1M | **~tied** |
| Person | 2.13 | 3.6M | 3.6M | 3.8M | 0.96x |
| Person | 3 | 3.6M | 3.7M | 3.8M | 0.98x |
