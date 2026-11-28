# Hearth gap: `AnonymousInstance` overrides use a type projection for inner types of the parent

Found by kindlings-mock while porting ScalaMock's `MockTest` ("mock an embedded trait").

**Status (2026-11-28, Hearth `0.4.5-29-g7665242-SNAPSHOT`): FIXED on Scala 3, still OPEN on Scala 2** in another form:
the override is declared with `this.Embedded` now, but `OverrideContext.returnType` is the parent's
`WithEmbedded.this.Embedded`, so an override body that names it (a mock stub's `handleStub(...).asInstanceOf[R]`) does
not type-check - see "Still failing on Scala 2" below. Reported to the Hearth session on 2026-11-28.

## Still failing on Scala 2 (0.4.5-29)

Hearth-only reproducer (`macro/Repro.scala` packaged with `scala-cli --power package macro --library -o macro.jar -f`,
`usage/Usage.scala` run with `--jar macro.jar --dep com.kubuszok::hearth:0.4.5-29-g7665242-SNAPSHOT --repository
https://central.sonatype.com/repository/maven-snapshots`):

```scala
//> using scala 2.13.18
//> using dep com.kubuszok::hearth:0.4.5-29-g7665242-SNAPSHOT
//> using repository https://central.sonatype.com/repository/maven-snapshots
//> using plugin com.kubuszok::hearth-cross-quotes:0.4.5-29-g7665242-SNAPSHOT
//> using options -Xsource:3
package repro

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

object Repro { def stub[A]: A = macro ReproMacros.stubImpl[A] }

class ReproMacros(val c: blackbox.Context) extends hearth.MacroCommonsScala2 {
  private def body[R: Type]: Expr[R] = Expr.quote((null: Any).asInstanceOf[R])

  def stubImpl[A: c.WeakTypeTag]: c.Expr[A] = {
    val ai = AnonymousInstance.parse[A].toEither.fold(e => Environment.reportErrorAndAbort(e.toString), identity)
    val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
      cm.method.asUntyped -> new OverrideBody {
        def apply(octx: OverrideContext): Expr_?? = {
          import octx.returnType.Underlying as R
          body[R].as_??
        }
      }
    }.toMap
    ai.construct(None, Map.empty, overrides).fold(e => Environment.reportErrorAndAbort(e.toString), identity)
  }
}
```

```scala
//> using scala 2.13.18
package usage

trait WithEmbedded {
  trait Embedded { def m(x: Int, y: Double): String }
  def referencesEmbedded(): Embedded
}

object Main {
  def main(args: Array[String]): Unit = println(repro.Repro.stub[WithEmbedded].referencesEmbedded())
}
// [error] type mismatch;
// [error]  found   : WithEmbedded.this.Embedded
// [error]  required: this.Embedded
```

Expected: the return (and parameter) types of `OverrideContext` relative to the anonymous class' `this`.

## Before 0.4.5-29

## Symptom

```scala
trait WithEmbedded {
  trait Embedded { def m(x: Int, y: Double): String }
  def referencesEmbedded(): Embedded
}

Mock.mock[WithEmbedded]
```

fails on Scala 3 with

```
error overriding method referencesEmbedded in trait WithEmbedded of type (): Embedded;
  method referencesEmbedded of type (): WithEmbedded#Embedded has incompatible type
```

and on Scala 2 (in `refchecks`, so `compileErrors` does not see it) with

```
incompatible type in overriding def referencesEmbedded(): this.Embedded (defined in trait WithEmbedded);
 found   : (): WithEmbedded#Embedded
 required: (): this.Embedded
```

## Cause

`AnonymousInstance.construct` declares each override with the member's type as seen from the parent type
(`asSeenFrom(WithEmbedded)`), so a path-dependent `this.Embedded` becomes the projection `WithEmbedded#Embedded`. The
override must keep the type relative to the new instance's `this` (the anonymous class' `this.Embedded`), as the
compiler itself does for `new WithEmbedded { def referencesEmbedded() = ... }`.

## Expected fix in Hearth

Substitute the parent's `this` type with the anonymous class' `this` (`ThisType` of the new class symbol) in the
override signatures, instead of seeing them from the parent type.

## In Kindlings

`mock/src/test/scala-3/.../EmbeddedTraitMockScala3Spec.scala` runs ScalaMock's test on Scala 3; the shared
`mock/src/test/scala/.../EmbeddedTraitMockSpec.scala` asserts the Scala 2 error (now a typer error, which
`compileErrors` sees). Documented in `docs/user-guide/mock.md` and `feature-parity.md` (mock).
