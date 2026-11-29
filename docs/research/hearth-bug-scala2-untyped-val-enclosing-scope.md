# Hearth bug: on Scala 2, `Environment.enclosingScope` fails for an untyped `val`/`def` holding the macro call (fixed for values)

Found by kindlings-di while porting macwire's test cases (`di/src/test/scala*/hearth/kindlings/di/upstream/`).

**Status (2026-11-29, Hearth `0.4.5-40-g8be33b5-SNAPSHOT`, kubuszok/hearth#429): FIXED for values.** Untyped `val`s
and `lazy val`s work, including members wired from each other ("Remaining case" below): listing the members no longer
infers their types, and `Enclosure.Class/Object.uninferredMembers` gives the type of an untyped member's right-hand side
typed with macros disabled (`unexpandedType`), which kindlings-di matches without inferring the member's type. See
`StrictValsInObjectSpec` ("wires untyped members from each other"). The ported macwire cases no longer carry type
ascriptions on values. Still open (see "Still open" below):

1. **untyped `def`s holding the macro call** (`def theA = wire[A]`, `def make(b: B) = wire[D]`):
   `Environment.enclosingMethodParameters` reads the signature of the method being typed;
2. **untyped `lazy val`s holding the macro call** hit the same in `enclosingMethodParameters` (worked around in
   kindlings-di, see below);
3. **`uninferredMembers` is empty for classes of a `c.typecheck`ed snippet** (e.g. `compileErrors("""...""")` in tests).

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

## Still open (Hearth 0.4.5-40)

### 1-2. `enclosingMethodParameters` reads the signature of the symbol being typed

`EnvironmentsScala2.enclosingMethodParameters` walks the owner chain from `c.internal.enclosingOwner` and returns
`symbol.asMethod.paramLists` of the first method. For an untyped `def` holding the macro call that symbol is the method
being typed (`LOCKED`), so `paramLists` (its `info`) throws a `CyclicReference`, which scalac reports as
`recursive method theA needs result type`. A `lazy val` is owned by its accessor, a method too, so an untyped
`lazy val x = macroCall` throws `recursive lazy value x needs type` the same way (a strict `val`'s owner is a field,
not a method, so the walk goes on to the enclosing method). Hearth-only reproducer:

```scala
// macro: the names of the enclosing method's parameters
def params: List[String] = macro ...; // Environment.enclosingMethodParameters.flatten.map(_.name)
object T {
  def f(x: Int) = Repro.params   // recursive method f needs result type
  lazy val g = Repro.params      // recursive lazy value g needs type
  def h(x: Int): List[String] = Repro.params // OK: List(x)
}
```

Expected: for a symbol being typed (`isBeingTyped`), read the parameters from its definition (the `DefDef`'s
`vparamss` symbols, typed before the right-hand side) instead of its signature; for a lazy accessor (no parameters),
return `Nil` as for a typed one - or skip it and go on to the enclosing method, which is what macwire sees.

kindlings-di (`WiringMacrosImpl.enclosingMethodParametersSafe`) treats the `CyclicReference` as "no parameters" when the
innermost enclosure is an `Enclosure.Value` (the `lazy val` case, the same result as with an ascription) and rethrows it
otherwise: for a `def` it cannot tell whether there are parameters, which must shadow members of the same type.

### 3. `uninferredMembers` does not see the classes of a `c.typecheck`ed snippet

`uninferredMembersOf` looks the class definition up in `c.enclosingUnit.body`. A class declared in code typed with
`c.typecheck` (`compileErrors("""trait T { val a = wire[A]; val c = wire[C] }""")`, as in the ported macwire failure
cases) is not there, so its untyped members are not listed and reading a sibling's `knownReturning` infers its type, as
before the fix: `compileErrors("trait Test { val theA = wire[A]; val theC = wire[C] }")` with `C(a: A, b: B)` reports
`Cannot find a value of type: [A]` instead of `[B]`. Expected: find the definition from the typer context of the
expansion (the enclosing template being typed) rather than from the compilation unit.

## In Kindlings

kindlings-di matches an uninferred member by its `unexpandedType` and references it (inferring its type) only when a
parameter needs it (`WiringMacrosImpl.uninferredCandidate`). The macwire port generator
(`scripts/port-macwire-test-cases.py`) no longer ascribes values (87 errors on Scala 2.13 without the ascriptions with
Hearth 0.4.5-29, 0 now); it still ascribes untyped `def`s holding a `wire` (1-2 above) and the members of the
`simpleValsDuplicateValue` / `simpleValsMissingValue` failure cases (3 above). `docs/user-guide/di.md` ("Differences
from macwire") tells Scala 2 users to write the result type of such `def`s. `StrictValsInObjectSpec` checks the
annotated form, untyped strict vals, and untyped members wired from each other (in an object, in both declaration
orders, and in a class).
