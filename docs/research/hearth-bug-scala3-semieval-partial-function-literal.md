# Hearth bug: on Scala 3, `semiEval` turns a `PartialFunction` literal into a plain function

**Status:** FIXED in Hearth `0.4.7-107-g11136d79-SNAPSHOT` (5de85bfd, kubuszok/hearth#588: a `PartialFunction` literal
evaluates to a `PartialFunction` defined only where a case matches); the oracle tests compile and pass. Found on 2026-12-25 with Hearth `0.4.7-85-g8665ff29-SNAPSHOT` (Scala 3.8.4). A regression: with
`0.4.7-41-gf5ae3e2a-SNAPSHOT` the same `semiEval` was refused ("Cannot semi-evaluate a lambda whose body uses a
match"), so Kindlings used the config at runtime.

## Symptom

`JsoniterConfig.default.withFieldNameMapper { case "firstName" => "given" }` (and the other `PartialFunction`
overloads of the jsoniter and circe configs) is evaluated at compile time to a `java.lang.reflect.Proxy` implementing
`Function1`, not `PartialFunction`. `JsoniterConfig.totalize` (`case pf: PartialFunction => pf.applyOrElse(s,
identity)`) then treats it as total, and every name the literal does not match fails the derivation:

```
Macro derivation failed with the following errors:
  - No case of the match matched lastName
```

`upstream-oracle-tests` (Scala 3: `JoOptimized`, `JuOptimized`) does not compile. Scala 2.13 is not affected.

## Reproducer (Hearth only)

`hearth-repros/downstream-0.4.8-r2/kindlings/semieval-partial-function-literal` (next to this repository's checkout):
`Expr.semiEval` of a `PartialFunction[String, String]` literal returns `Right` of a value that cannot be cast to
`PartialFunction` (`ClassCastException: class jdk.proxy4.$Proxy4 cannot be cast to class scala.PartialFunction`).

## Workaround

None was needed: the failing tests stayed as they were until the fix.
