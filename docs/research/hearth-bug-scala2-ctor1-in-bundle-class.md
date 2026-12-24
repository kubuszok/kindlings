# Hearth bug: on Scala 2, `Type.Ctor1.of[X]` for `type X[A] = Any` fails when written in the bundle class (fixed)

**Status:** FIXED in Hearth 0.4.8 (one type constructor engine behind every `Type.CtorN`). Re-run on 2026-12-24 against
Hearth `0.4.7-41-gf5ae3e2a-SNAPSHOT` (Scala 2.13.18): `in class: Success(...) / in self-typed trait: Success(...)`. It
failed up to Hearth `0.4.5-29-g7665242-SNAPSHOT`. Scala 3 was not affected.

## Symptom

`Type.Ctor1.of[Local.WCtor1]` for a type constructor that ignores its argument (`type WCtor1[A] = Any`, the "witness"
constructor Kindlings' HKT derivations use) throws `java.util.NoSuchElementException: last of empty list` when it is
written directly in a class extending `hearth.MacroCommonsScala2`. The same expression in a trait self-typed as
`hearth.MacroCommons` works. Kindlings writes these `Type.Ctor1.of` calls in the shared, self-typed `*MacrosImpl` traits,
so it is not affected today, but a macro bundle written the obvious way is.

## Reproducer (Hearth only)

`m/M.scala`:

```scala
//> using scala 2.13.18
//> using dep com.kubuszok::hearth:0.4.5-29-g7665242-SNAPSHOT
//> using repository https://central.sonatype.com/repository/maven-snapshots
package m
import scala.language.experimental.macros
import scala.reflect.macros.blackbox
object Local { type WCtor1[A] = Any }
object M { def test: String = macro MM.impl }
trait Shared { this: hearth.MacroCommons =>
  def mkShared = Type.Ctor1.of[Local.WCtor1]
}
class MM(val c: blackbox.Context) extends hearth.MacroCommonsScala2 with Shared {
  private def mkLocal = Type.Ctor1.of[Local.WCtor1]
  def impl: c.Tree = {
    val a = scala.util.Try(mkLocal.toString).toString
    val b = scala.util.Try(mkShared.toString).toString
    c.universe.Literal(c.universe.Constant(s"in class: $a / in self-typed trait: $b"))
  }
}
```

`lib/Lib.scala` (the same alias in another compilation unit, for a variant of the test; not used by the run below):

```scala
//> using scala 2.13.18
package lib
object Aliases { type WCtor1[A] = Any }
```

`U.scala`:

```scala
//> using scala 2.13.18
object U { def main(a: Array[String]): Unit = println(m.M.test) }
```

Run:

```bash
scala-cli --power package m --library -o m.jar -f
scala-cli run U.scala --jar m.jar --dep com.kubuszok::hearth:0.4.5-29-g7665242-SNAPSHOT \
  --repository https://central.sonatype.com/repository/maven-snapshots
```

Output (Hearth `0.4.5-29-g7665242-SNAPSHOT`):

```
in class: Failure(java.util.NoSuchElementException: last of empty list) / in self-typed trait: Success(m.Shared$$anon$1@3a61649c)
```

## Workaround (no longer needed)

Writing the `Type.Ctor1.of[...]` call in a trait self-typed as `hearth.MacroCommons` (as Kindlings does) avoided it.
Since Hearth 0.4.8 the call works in the bundle class too.
