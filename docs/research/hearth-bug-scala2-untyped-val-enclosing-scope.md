# Hearth bug: on Scala 2, `Environment.enclosingScope` fails for an untyped `val`/`def` holding the macro call (partly fixed)

Found by kindlings-di while porting macwire's test cases (`di/src/test/scala*/hearth/kindlings/di/upstream/`).

**Status (2026-11-28, Hearth `0.4.5-29-g7665242-SNAPSHOT`): PARTLY FIXED.** The member holding the macro call works
untyped now (`Enclosure.Value.tpe` is `Any` while the member is typed, and the member is left out of the enclosing
class's `members`), see `StrictValsInObjectSpec` ("wires untyped strict vals"). Still failing: **untyped members whose
macro calls need each other** - see "Remaining case" below. The ported macwire cases keep their type ascriptions.

## Symptom

On Scala 2.13 a macro that reads `Environment.enclosingScope` cannot be the right-hand side of a `val`, `lazy val` or
`def` without an explicit type:

```scala
object Module {
  val a = new A()
  val c = wire[C]          // error: recursive value c needs type
  def make(b: B) = wire[D] // error: recursive method make needs result type
}
```

With a type ascription (`val c: C = wire[C]`) it works. macwire's own documentation and test cases write untyped
`lazy val x = wire[X]` everywhere, so every macwire module ported to kindlings-di on Scala 2 needs the ascriptions.
Scala 3 is not affected for members; on Scala 3 the same happens for an untyped **local** `val` in a method body
(`val errors = compileErrors(...)` in a test).

## Cause

`hearth/src/main/scala-2/hearth/EnvironmentsScala2.scala`, `toEnclosure`:

- an enclosing `val`/`var`/`lazy val` becomes `Enclosure.Value(..., symbol.typeSignature.finalResultType)`: the type of
  the very definition being typed is forced while its right-hand side (the macro call) is being typed - a cyclic
  reference, reported by scalac as "recursive value c needs type";
- an enclosing class/object lists `UntypedMethod.methods(tpe)` with their signatures, which forces the types of the
  sibling members as well (an untyped sibling `lazy val b = wire[B]` is typed, expanding its own `wire`, which reads the
  enclosing scope again).

## Expected fix in Hearth

Make `Enclosure.Value.tpe` lazy (or `Option`, `None` while the symbol is being typed, as `Enclosure.Method.tpe` already
is), and skip - or describe lazily - members whose signature is not computed yet (`sym.rawInfo.isComplete == false`),
instead of completing them. macwire does the latter: it never forces the member under definition, and reads the type of
an untyped sibling whose right-hand side is a `wire[X]` call as `X` without typing it.

## Remaining case (Hearth 0.4.5-29)

```scala
object Test {
  lazy val a = wire[A]
  lazy val b = wire[B] // B(a: A)
}
```

Typing `a` expands its `wire`, which reads the type of the untyped sibling `b`; typing `b` expands its `wire` while `a`
is being typed, so Hearth leaves `a` out of the members (correct for Hearth, the type of `a` is not known yet) and
`wire[B]` reports `Cannot find a value of type: [A]` (followed by `recursive lazy value a needs type`). Hearth-only check
of the Hearth part (it behaves as intended):

```scala
// macro: the declared members of the closest enclosing class/object, with their types
enclosingScope.iterator.collectFirst {
  case enc: Enclosure.Object => enc.members.filter(_.isDeclared).map(m => m.name + ": " + m.knownReturning.map(_.plainPrint))
}
object Two { lazy val a = repro.Repro.members(); lazy val b = repro.Repro.members() }
// Two.a == "Some(List(b: Some(java.lang.String)))", Two.b == "Some(List())"
```

So the remaining part is a feature request: macwire reads the type of an untyped sibling whose right-hand side is a
`wire[X]` call as `X` from the tree, without typing it. That would need Hearth to expose such a member's right-hand side
(or a syntactic type) while it is being typed. Asked in the Hearth session on 2026-11-28.

## In Kindlings

The ported macwire cases carry the type ascriptions (the generator adds them, see the header of
`MacwireTestCasesSpec`; without them 87 errors on Scala 2.13 with Hearth 0.4.5-29, all of the "Remaining case" kind),
and `docs/user-guide/di.md` ("Differences from macwire") tells Scala 2 users to annotate members wired from each other.
`StrictValsInObjectSpec` checks both the annotated and the untyped form.
