# Hearth bug: on Scala 2, `Environment.enclosingScope` fails for an untyped `val`/`def` holding the macro call (fixed)

Found by kindlings-di while porting macwire's test cases (`di/src/test/scala*/hearth/kindlings/di/upstream/`).

**Status (2026-11-29, Hearth `0.4.5-62-g82705b6-SNAPSHOT`, kubuszok/hearth#429 and #438): FIXED.** The ordering
limitation of untyped `def`s ("Remaining limitation" below) is fixed in #443 (the rebased #438), except for generic untyped `def`s and
`def`s whose parameter types depend on other parameters. Untyped `val`s, `lazy val`s and `def`s holding the
macro call work, including members wired from each other: listing the members no longer infers the types of values,
`Enclosure.Class/Object.uninferredMembers` gives the type of an untyped member's right-hand side typed with macros
disabled (`unexpandedType`), which kindlings-di matches without inferring the member's type (also for the classes of a
`c.typecheck`ed snippet), and `Environment.enclosingMethodParameters` reads the parameters of a `def` being typed from
its definition (`Nil` for a value being typed). See `StrictValsInObjectSpec`.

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

## Remaining limitation (Hearth 0.4.5-41): untyped `def`s are typed when the members are listed

Hearth still infers the signature of an untyped `def` while it lists the members of its class (a `def`'s signature
includes its parameters, which `members` exposes). So while a member is typed (its macro expanded), every untyped
sibling `def` is typed too, expanding its own macro - and if that `def` needs the member being typed, the member is not
a candidate yet:

```scala
object T {
  lazy val a = wire[A]
  def make(b: B) = wire[C] // C(a: A, b: B): Cannot find a value of type: [A]
}
trait U {
  def theA = wire[A]
  def theB = wire[B]
  def theC = wire[C]       // C(a: A, b: B): Cannot find a value of type: [A]
}
```

Typing `a` (resp. `theA`) lists the members, which types `make` (resp. `theB`, and from there `theC`), whose `wire`
needs `a` (resp. `theA`, `theB`), still being typed. Declaring the `def` before the members it needs, or writing its
result type, works. Hearth-only reproducer:

```scala
// macro: the names of the declared members of the closest enclosing object
object Two { lazy val a = Repro.members(); def b(x: Int) = Repro.members() }
// expanding `a` types `b` (its macro expands while `a` is being typed): `b`'s expansion does not list `a`
```

Expected: describe an untyped `def` among `members` without inferring its result type (its parameters are known from
the definition), e.g. with a lazy `knownReturning`, as for values (`uninferredMembers` could list it, with
`unexpandedType` typed with its parameters in scope).

The two ported macwire cases of this shape (`methodMixedOk`, `simpleDefsInTrait`) keep a result type on the dependent
`def` (`scripts/port-macwire-test-cases.py`, `case_ascriptions`).

## In Kindlings

kindlings-di matches an uninferred member by its `unexpandedType` and references it (inferring its type) only when a
parameter needs it (`WiringMacrosImpl.uninferredCandidate`). The macwire port generator no longer ascribes anything
(87 errors on Scala 2.13 without the ascriptions with Hearth 0.4.5-29, 2 with 0.4.5-41: the remaining limitation above,
0 with 0.4.5-49 / #438). `StrictValsInObjectSpec` checks untyped strict vals, untyped members wired
from each other (in an object, in both declaration orders, and in a class), and untyped `def`s wired from their
parameters and their siblings, declared before or after the members they need, also in a trait.
