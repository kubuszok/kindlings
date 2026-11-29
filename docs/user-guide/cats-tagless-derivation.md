# Cats Tagless Derivation

Drop-in replacement for [cats-tagless](https://typelevel.org/cats-tagless/)'s `Derive.*` / `derived` macros — derives `FunctorK`, `ContravariantK`, `InvariantK`, `ApplyK`, `SemigroupalK`, and `Instrument` for tagless-final algebras (both `trait Alg[F[_]]` and `case class Alg[F[_]]`), on Scala 2.13 **and** Scala 3.

## Installation

!!! example "sbt"

    ```scala
    libraryDependencies += "com.kubuszok" %% "kindlings-cats-tagless-derivation" % "{{ kindlings_version() }}"
    ```

    Cross-platform (JVM / Scala.js / Scala Native):

    ```scala
    libraryDependencies += "com.kubuszok" %%% "kindlings-cats-tagless-derivation" % "{{ kindlings_version() }}"
    ```

!!! example "Scala CLI"

    ```scala
    //> using dep com.kubuszok::kindlings-cats-tagless-derivation:{{ kindlings_version() }}
    ```

The `org.typelevel::cats-tagless-core` dependency (which provides `FunctorK`, `InvariantK`, `Instrument`, …) is brought in transitively.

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

??? example "Deriving FunctorK and transforming an algebra's effect"

    ```scala
    //> using scala {{ scala.2_13 }}
    //> using dep com.kubuszok::kindlings-cats-tagless-derivation:{{ kindlings_version() }}

    import hearth.kindlings.catstaglessderivation._
    import cats.tagless.FunctorK
    import cats.arrow.FunctionK

    trait UserRepo[F[_]] {
      def find(id: Int): F[String]
    }

    val functorK: FunctorK[UserRepo] = KindlingsFunctorK.derived

    // an interpreter that runs in Option
    val optionRepo: UserRepo[Option] = new UserRepo[Option] {
      def find(id: Int): Option[String] = if (id == 1) Some("Alice") else None
    }

    // lift the whole algebra from Option into List via a natural transformation
    val toList: FunctionK[Option, List] = new FunctionK[Option, List] {
      def apply[A](fa: Option[A]): List[A] = fa.toList
    }

    val listRepo: UserRepo[List] = functorK.mapK(optionRepo)(toList)

    println(listRepo.find(1))
    // expected output:
    // List(Alice)
    ```

## Derived type classes

| Method | Derives | Use |
|--------|---------|-----|
| `KindlingsFunctorK.derived[Alg]` | `cats.tagless.FunctorK[Alg]` | `mapK` — map an algebra's effect `F ~> G` (covariant occurrences) |
| `KindlingsContravariantK.derived[Alg]` | `cats.tagless.ContravariantK[Alg]` | `contramapK` — for algebras where `F` appears only in contravariant position |
| `KindlingsInvariantK.derived[Alg]` | `cats.tagless.InvariantK[Alg]` | `imapK` — for algebras where `F` appears in both positions |
| `KindlingsApplyK.derived[Alg]` | `cats.tagless.ApplyK[Alg]` | `productK` / `mapK` (extends `FunctorK` + `SemigroupalK`) |
| `KindlingsSemigroupalK.derived[Alg]` | `cats.tagless.SemigroupalK[Alg]` | `productK` — combine two interpreters into one over `Tuple2K` |
| `KindlingsInstrument.derived[Alg]` | `cats.tagless.aop.Instrument[Alg]` | weave aspect-oriented instrumentation around each method |

Each entry point is an `inline def derived` on Scala 3 and a `def derived` macro on Scala 2 — the call shape is identical on both.

## Supported algebra shapes

| Shape | Support |
|-------|---------|
| `trait Alg[F[_]]` with `F[_]`-returning methods (`def get(id: Int): F[String]`) | Yes |
| `case class Alg[F[_]]` with `F[_]` fields (`a: F[Int]`, `b: F[String]`) | Yes |
| Mixed members — some `F[_]`, some plain (`def version: String`) | Yes (plain members preserved, only `F[_]` ones transformed; in a trait algebra `SemigroupalK`/`ApplyK` combine both algebras' plain results with their `Semigroup` when there is one, like cats-tagless, else keep the first's) |
| Polymorphic methods (`def m[A](a: A): F[List[A]]`), multiple parameter lists, by-name / default arguments, varargs | Yes |
| Dependent method types (`def dependent[A](f: DepFn[A])(out: f.Out): F[A => f.Out]`) | Yes |
| `F[_]` in argument position (`def transform(in: F[Int]): F[String]`) | Yes via `InvariantK` |
| Nested algebras (`inner: InnerAlg[F]`) | Yes |
| Recursive / nested algebra without an explicit instance for the inner type | Yes (the inner instance is derived recursively) |
| Algebras with no `F[_]` members at all | Yes via `ContravariantK` / `InvariantK` (all members preserved verbatim) |
| `sealed trait Alg[F[_]]` / Scala 3 `enum Alg[F[_]]` whose cases are case-class algebras (recursive ones too: `Branch(left: Tree[F], right: Tree[F])`) | Yes for `FunctorK` / `ContravariantK` / `InvariantK` (like cats-tagless-data) |
| `F` nested in a type with several arguments — trait members (`def either(i: Int): EitherT[F, String, Int]`) and case-class fields (`errors: EitherT[F, String, Int]`, `f: Kleisli[F, A, B]`, `Tuple2K[F, Option, A]`) | Yes, through cats-tagless' `FunctorK` / `ContravariantK` / `InvariantK` / `SemigroupalK` of `[F[_]] =>> T[F]` (or yours); a type without one (e.g. `List[F[A]]`) is a compile error, like cats-tagless |
| Algebras with extra type parameters (`trait Alg[F[_], T]`) | Yes, with a named alias passed explicitly: `type AlgString[F[_]] = Alg[F, String]; KindlingsFunctorK.derived[AlgString]` (Scala 2 and 3; on Scala 3 also the type lambda `[F[_]] =>> Alg[F, String]`). On Scala 2 a type lambda is not supported - kind-projector's `Alg[*[_], String]`, or the one scalac infers when the type argument is left out |
| Algebras with type members (`trait Alg[F[_]] { type T; def a(i: Int): F[T] }`, also bounded `type T <: A` and type constructors `type TC[X]`) | Yes. Refined (`type AlgString[F[_]] = Alg[F] { type T = String }`, cats-tagless' `Alg.Aux[F, String]`, passed as the explicit type argument): the derived instance keeps the refinement, so `mapK(alg)(fk).a(1): G[String]`. Plain (`KindlingsFunctorK.derived[Alg]`): the derived instance takes the members over from the source algebra (`type T = alg.T`), like cats-tagless |

Not ported: cats-tagless' `Derive.functor` & co. for kind `* -> *` algebras,
`Derive.const` / `void` / `readerT`, and `Aspect`.

## Debugging

Enable derivation logging with an import:

```scala
import hearth.kindlings.catstaglessderivation.debug._
```

Or globally via a scalac option:

```
-Xmacro-settings:catsTaglessDerivation.logDerivation=true
```

The macro timeout (default 5 seconds) can be raised per module:

```
-Xmacro-settings:catsTaglessDerivation.timeout=30s
```

## Benchmarks

Scala 2.13 (cats-tagless' `Derive.*` macros; on Scala 3 they are `@experimental`), `CatsTaglessBenchmark`: a trait algebra
with `F[Int]`, `EitherT[F, String, Int]`, `Kleisli[F, String, Int]` and plain members, transformed with
`FunctionK[Option, List]`. 3 forks / 5 warmup / 10 measurement iterations, other benchmarks running on the same machine.

| Operation | Kindlings | cats-tagless |
|-----------|-----------|--------------|
| `mapK` once, then calling the four members | 144M ops/s (56 B/op) | 119M ops/s (56 B/op) |
| `mapK` and calling the four members | 124M ops/s (80 B/op) | 125M ops/s (80 B/op) |
| `productK` once, then calling the four members | 33M ops/s (264 B/op) | 32M ops/s (264 B/op) |
