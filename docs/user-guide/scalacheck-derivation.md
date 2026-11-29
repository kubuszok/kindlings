# ScalaCheck Derivation

Derives `Arbitrary`, `Cogen`, and `Shrink` instances for case classes, sealed traits, Scala 3 enums, Java enums, and more. Replaces manual instance definitions and scalacheck-shapeless.

## Installation

!!! example "sbt"

    ```scala
    libraryDependencies += "com.kubuszok" %% "kindlings-scalacheck-derivation" % "{{ kindlings_version() }}"
    ```

    Cross-platform (JVM / Scala.js / Scala Native):

    ```scala
    libraryDependencies += "com.kubuszok" %%% "kindlings-scalacheck-derivation" % "{{ kindlings_version() }}"
    ```

!!! example "Scala CLI"

    ```scala
    //> using dep com.kubuszok::kindlings-scalacheck-derivation:{{ kindlings_version() }}
    ```

!!! note
    You also need `scalacheck` as a runtime dependency:

    ```scala
    libraryDependencies += "org.scalacheck" %%% "scalacheck" % "{{ libraries.scalacheck }}"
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

??? example "Generating random case class instances"

    ```scala
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::kindlings-scalacheck-derivation:{{ kindlings_version() }}
    //> using dep org.scalacheck::scalacheck:{{ libraries.scalacheck }}

    import hearth.kindlings.scalacheckderivation._
    import hearth.kindlings.scalacheckderivation.extensions._
    import org.scalacheck.Arbitrary

    case class Person(name: String, age: Int)

    // Extension method on Arbitrary companion
    implicit val arbPerson: Arbitrary[Person] = Arbitrary.derived[Person]

    // Generate a random sample — derivation produces valid instances
    val sample = Arbitrary.arbitrary[Person].sample
    println(sample.isDefined)
    // expected output:
    // true
    ```

## API

### Derivation methods

ScalaCheck derivation works via extension methods on the ScalaCheck companion objects and via standalone `Derive*` objects:

| Method | Returns | Description |
|--------|---------|-------------|
| `Arbitrary.derived[A]` | `Arbitrary[A]` | Derive via extension method on companion |
| `DeriveArbitrary.derived[A]` | `Arbitrary[A]` | Derive via standalone object |
| `Cogen.derived[A]` | `Cogen[A]` | Derive via extension method on companion |
| `DeriveCogen.derived[A]` | `Cogen[A]` | Derive via standalone object |
| `Shrink.derived[A]` | `Shrink[A]` | Derive via extension method on companion |
| `DeriveShrink.derived[A]` | `Shrink[A]` | Derive via standalone object |

No configuration class is needed -- derivation is fully automatic based on the type structure.

### Supported types

- **Case classes** -- generates random values for each field
- **Sealed traits / enums** -- randomly selects a subtype
- **Scala 3 enums** -- randomly selects an enum value
- **Java enums** -- randomly selects an enum constant
- **Recursive types** -- handled automatically, no `Lazy` / `Recursive` / `RecursionFallback` markers needed: the size
  shrinks with depth, and at size 0 only the cases of a sealed trait that cannot recurse are generated
- **Named tuples** -- supported on Scala 3
- **Opaque types** -- supported when the underlying type has an instance
- **Literal types** (`"foo"`, `42`, `true`, ...) -- always generate their value, and all their values perturb a seed
  alike (like scalacheck-derived-extras' literal instances)
- **Union types** (Scala 3) -- `Int | String`, `"a" | "b" | "c"`, unions of case classes: a member is picked with
  `Gen.oneOf`, and `Cogen`/`Shrink` dispatch on the member (like scalacheck-derived-extras' union instances)
- **Value types with smart constructors** -- refined / Iron types, opaque types or custom `IsValueType` providers whose
  constructor returns an `Either` are generated from the underlying type's generator: a value the constructor rejects
  is regenerated (up to 100 candidates, then the generator fails with `Gen.fail`, which `forAll` counts as discarded),
  and `Shrink` drops the shrunk candidates the constructor rejects
- **Everything ScalaCheck supports out of the box** -- primitives, `String`, `BigInt`/`BigDecimal`, `UUID`, `Symbol`,
  durations, `java.time.*`, throwables, ... use ScalaCheck's own instances (whatever the ScalaCheck version on the
  classpath provides)
- **Collections, maps, `Option`, `Either`, `Try` and tuples** -- derived structurally, so their elements are derived
  too and need no instance in scope (ScalaCheck's own combinators for them would require one)
- **Functions (`Function0`-`Function22`), `PartialFunction`, `Future` and `Gen`** -- derived too: `Arbitrary` for a
  function derives the `Cogen`s of its arguments and `Cogen` for a function derives the `Arbitrary`s of its arguments,
  all within the same macro expansion, so e.g. `MyCaseClass => Int` needs no instance in scope
- **Custom collections** -- any container with an `IsCollection`/`IsMap` provider on the classpath (e.g. cats
  `NonEmptyList`, `NonEmptyMap`, `Chain` from `kindlings-cats-integration`) is built through the provider's smart
  constructor: `Arbitrary` regenerates a rejected (e.g. empty) candidate with at least one element, and `Shrink` drops
  candidates the constructor rejects, so a non-empty container never shrinks to an empty one
- **Same results as ScalaCheck and the upstream derivations** -- for the same seed, `Arbitrary` generates exactly the
  values that ScalaCheck's own instances and scalacheck-derived generate: case classes generate their fields in order,
  sealed traits pick a subtype with `Gen.oneOf` at the size minus one (nested sealed traits are flattened: every
  subtype has the same chance, also one reachable through several sealed traits), and `Option`, `Either`, `Try`, collections and
  maps use ScalaCheck's own generators (`Gen.option`, `Gen.either`, `Gen.buildableOf`, ...). Only containers of a
  recursive type (e.g. `children: List[Tree]`) deviate: they halve the size at each level so that generation
  terminates. Collections shrink with ScalaCheck's own algorithm, and
  `Cogen` perturbs seeds like ScalaCheck's instances and like scalacheck-shapeless / scalacheck-derived do for case
  classes (every field, then `Cogen[Unit]`); a sealed-trait value shrinks only within its own subtype and its `Cogen`
  perturbs with the subtype's `Cogen` and then its index (like scalacheck-derived). See
  [feature parity](feature-parity.md#scalacheck-derivation) for what the upstream oracle checks

!!! note "Shrink and nested types"

    `Shrink` derivation ignores the implicits ScalaCheck itself provides in `Shrink`'s companion - above all the
    catch-all no-op `Shrink.shrinkAny` and the generic combinators for collections, `Option`, `Either` and tuples,
    which would otherwise pass `shrinkAny` to their elements - while searching for implicits, so nested case classes,
    sealed traits, collections, etc. are shrunk structurally even without a `Shrink` in scope. ScalaCheck's instances
    for primitives, `String`, durations, etc. are still used for those types. Any other
    `Shrink` in scope still wins - to opt a type out, provide e.g. `implicit val noShrink: Shrink[X] = Shrink.shrinkAny`.
    Types that cannot be derived still fall back to `Shrink.shrinkAny`.

## Usage examples

??? example "Sealed trait with property-based testing"

    ```scala
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::kindlings-scalacheck-derivation:{{ kindlings_version() }}
    //> using dep org.scalacheck::scalacheck:{{ libraries.scalacheck }}

    import hearth.kindlings.scalacheckderivation._
    import hearth.kindlings.scalacheckderivation.extensions._
    import org.scalacheck.{Arbitrary, Prop}

    sealed trait Shape
    case class Circle(radius: Double) extends Shape
    case class Rectangle(width: Double, height: Double) extends Shape

    implicit val arbShape: Arbitrary[Shape] = Arbitrary.derived[Shape]

    val prop = Prop.forAll { (shape: Shape) =>
      shape match {
        case Circle(_)       => true
        case Rectangle(_, _) => true
      }
    }

    prop.check()
    // + OK, passed 100 tests.
    ```

??? example "Cogen for function generation"

    ```scala
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::kindlings-scalacheck-derivation:{{ kindlings_version() }}
    //> using dep org.scalacheck::scalacheck:{{ libraries.scalacheck }}

    import hearth.kindlings.scalacheckderivation._
    import hearth.kindlings.scalacheckderivation.extensions._
    import org.scalacheck.{Arbitrary, Cogen, Gen}

    case class Point(x: Int, y: Int)

    // Cogen lets ScalaCheck generate functions *from* your type
    implicit val cogenPoint: Cogen[Point] = Cogen.derived[Point]

    // Now ScalaCheck can generate Point => String functions
    val genFn: Gen[Point => String] = Arbitrary.arbitrary[Point => String]
    val fn = genFn.sample.get
    println(fn(Point(1, 2)))
    ```

??? example "Shrink for minimal failing cases"

    ```scala
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::kindlings-scalacheck-derivation:{{ kindlings_version() }}
    //> using dep org.scalacheck::scalacheck:{{ libraries.scalacheck }}

    import hearth.kindlings.scalacheckderivation._
    import hearth.kindlings.scalacheckderivation.extensions._
    import org.scalacheck.Shrink

    case class Config(retries: Int, timeout: Long, label: String)

    implicit val shrinkConfig: Shrink[Config] = Shrink.derived[Config]

    // Shrink produces smaller variants of a failing input
    val original = Config(100, 5000L, "production")
    val shrunk = Shrink.shrink(original).take(5).toList
    shrunk.foreach(println)
    ```

??? example "Recursive data types"

    ```scala
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::kindlings-scalacheck-derivation:{{ kindlings_version() }}
    //> using dep org.scalacheck::scalacheck:{{ libraries.scalacheck }}

    import hearth.kindlings.scalacheckderivation._
    import hearth.kindlings.scalacheckderivation.extensions._
    import org.scalacheck.Arbitrary

    case class Tree(value: Int, children: List[Tree])

    // No Lazy wrapper needed -- recursion is handled automatically
    implicit val arbTree: Arbitrary[Tree] = Arbitrary.derived[Tree]

    // Recursive types may produce deep trees; retry if sample is None
    val sample = Iterator.continually(Arbitrary.arbitrary[Tree].sample).flatten.next()
    println(sample)
    ```

## Debugging

Enable debug logging to see the derivation process:

```scala
import hearth.kindlings.scalacheckderivation.debug._
```

Or via scalac option:

```
-Xmacro-settings:scalacheckDerivation.logDerivation=true
```

## Comparison with scalacheck-shapeless

### Feature differences

| Feature | scalacheck-shapeless | Kindlings |
|---------|---------------------|-----------|
| Same API on Scala 2.13 and 3 | No (Scala 2 only) | Yes |
| Arbitrary derivation | Yes | Yes |
| Cogen derivation | Yes | Yes |
| Shrink derivation | Yes | Yes |
| Recursive types | Needs an explicit `Recursive[T]` (else `StackOverflowError`) | Just works (automatic size-based termination) |
| Scala 3 enums | No | Yes |
| Java enums | No (not derived) | Yes (JVM) |
| Named tuples | No | Yes |
| Opaque types | No | Yes |
| No shapeless dependency | No | Yes |
