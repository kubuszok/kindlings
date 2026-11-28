# Hearth findings from the jsoniter-scala parity work (2026-11)

Found while porting jsoniter-scala's own `JsonCodecMakerSpec` (v2.42.3) into the oracle suite
`JsoniterUpstreamSpecOracleSpec` (upstream-oracle-tests). Hearth `0.4.5-18-g99ac2ae-SNAPSHOT`, Scala 3.8.4 / 2.13.18.

The other findings of that batch (a Java enum nested in a Java class, `Enumeration` children that are not accessible,
field names starting or ending with a space and encoded names printed on Scala 2) were fixed in Hearth
`0.4.5-29-g7665242-SNAPSHOT`; their cases are back in the oracle suite (`nestedJavaEnumTop`, `operators`). Java enums
read from a class file are only partly fixed: see `hearth-bug-java-enum-unreferenced-constants.md`. Default values of a
case class nested in a trait are fixed on Scala 2 only: see 2 below.

## 1. The `Factory` summoned for an abstract collection type is the one of its element type's companion (Scala 2 + 3)

**Status:** NOT A HEARTH BUG - kept as a documented difference (maintainer decision). A plain
`implicitly[scala.collection.Factory[...]]` gives the same result on 2.13.18 and 3.8.4: it is Scala's implicit search.
Documented in `docs/user-guide/feature-parity.md` ("Collections typed as an abstract collection type"); visible as the
expected differences of `defaults / mutableIterables`, `defaults / mutableMaps` and the two "rebuilt as the declared
implementations" tests.

`IsCollectionProviderForScalaCollection` summons `scala.collection.Factory[Item, A]`. `Factory[-A, +C]` is covariant in
the collection, and the implicit scope of `Factory[Item, Coll[Item]]` includes the companion of `Item`. When `Item` is
itself a collection which is a subtype of `Coll[_]`, its companion's `iterableFactory` / `mapFactory`
(`Factory[X, Item[X]]`, with `X = Item`) is more specific than `Coll`'s own and wins:

```scala
implicitly[Factory[mutable.Stack[Float], mutable.IndexedSeq[mutable.Stack[Float]]]]
// builds a mutable.Stack[mutable.Stack[Float]], not mutable.IndexedSeq's default (ArrayBuffer)
implicitly[Factory[(Float, mutable.ListMap[BigInt, String]), mutable.Map[Float, mutable.ListMap[BigInt, String]]]]
// builds a mutable.ListMap (linear-time inserts), not a mutable.HashMap
```

So `mutable.Map[K, mutable.ListMap[..]]`, `Set[ListSet[A]]`, `collection.Seq[Vector[A]]`, `Iterable[Queue[A]]`, ... are
decoded into the element type's implementation. Besides the observable class, this is a performance trap when the
element type is a linear-time collection (`ListMap`, `ListSet`). jsoniter-scala builds the declared type's own default.

(A possible change, not planned: resolve the factory of the standard library's abstract collection types from the
collection type's own companion, `Coll.iterableFactory[Item]` / `mapFactory`, instead of the implicit search.)

## 2. A case class nested in a trait: `Type.companionObject` throws on Scala 3

**Status:** OPEN on Scala 3 (Hearth `0.4.5-29-g7665242-SNAPSHOT`, re-run 2026-11-28; reported to the Hearth session).
Scala 2.13 is fixed in 0.4.5-29 (the codecs derive and pass the oracle). Asserted by `JsoniterUpstreamSpecOracleSpec`
"gaps"; the fixtures are `JUNestedDefaults.User` and `JUNestedDefaults.Box[Int]` (jsoniter-scala issue 1245).

```scala
trait JUNestedDefaults {
  case class User(name: String, age: Int = 42)
  case class Box[A](a: A, tags: List[String] = List("x"))
}
object JUNestedDefaults extends JUNestedDefaults

KindlingsJsonValueCodec.derived[JUNestedDefaults.User] // Scala 3, in upstream-oracle-tests:
// Macro derivation failed with the following errors:
//   - Expected type: JUNestedDefaults.this.User
//     Actual type: hearth.kindlings.oracle.jsoniter.JUNestedDefaults.User
//     Expression: hearth.kindlings.oracle.jsoniter.JUNestedDefaults.User
```

It fails in the "handle as value type" rule: the `IsValueType` providers of the integrations on that module's classpath
(refined, newtype, neotype, iron, ...) ask for the companion object, and Hearth's `Type.companionObject` /
`pseudoCompanionObject` throw. In jsoniter-derivation's own tests (no such providers) the same codec derives. Default
values themselves work (`Parameter.defaultValue` + `Method.fold` gives `age=42`). Hearth-only reproducer (Scala 3.8.4,
cross-quotes plugin; the macro packaged with `scala-cli --power package macro --library -o macro.jar -f`, the usage run
with `--jar macro.jar`):

```scala
class ReproMacros(q: Quotes) extends hearth.MacroCommonsScala3(using q) {
  def companions[A: Type]: Expr[String] = {
    def show(f: => Option[Expr_??]): String =
      scala.util.Try(f.map(e => s"${e.value.prettyPrint}: ${e.Underlying.prettyPrint}")) match {
        case scala.util.Success(v) => v.toString
        case scala.util.Failure(e) => "threw " + e.getMessage.linesIterator.map(_.trim).mkString(" ")
      }
    Expr(s"companionObject=${show(Type[A].companionObject)}; pseudoCompanionObject=${show(Type[A].pseudoCompanionObject)}")
  }
}
// trait NestedDefaults { case class User(name: String, age: Int = 42) }; object NestedDefaults extends NestedDefaults
// repro.Repro.companions[NestedDefaults.User] ==
//   "companionObject=threw  Expected type: NestedDefaults.this.User Actual type: usage.NestedDefaults.User
//    Expression: usage.NestedDefaults.User; pseudoCompanionObject=threw  (the same)"
```

The module type keeps the trait's `this` while the expression goes through the object's path (the family of the Scala 2
`this`-prefix bug, `hearth-bug-scala2-singleton-this-prefix.md`).
