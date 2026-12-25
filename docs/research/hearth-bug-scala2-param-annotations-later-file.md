# Hearth bug: on Scala 2, annotations of a case class in a file type-checked later are untyped

**Status:** FIXED in Hearth `0.4.7-107-g11136d79-SNAPSHOT` (ff47850e, kubuszok/hearth#594: annotations of a class
type-checked later no longer include the typer's placeholders); tapir-schema-derivation and the oracle tests pass. Found on 2026-12-25 with Hearth `0.4.7-85-g8665ff29-SNAPSHOT` (Scala 2.13.18). A regression: with
`0.4.7-41-gf5ae3e2a-SNAPSHOT` the same code works.

## Symptom

`tapir-schema-derivation` (Scala 2) fails for every case class with annotated fields that is defined in
`src/test/scala/.../examples.scala` and derived in `KindlingsSchemaSpec.scala` (sbt passes the files sorted by path,
so the spec is type-checked first):

```
Macro derivation failed with the following errors:
  - Unsupported type for `showCodePretty`:
    <notype>
    ...
    inside:
    <no parents ?>
```

The annotation expressions of `Parameter.annotations` have the type `NoType`, so splicing them (or printing them)
fails.

## Reproducer (Hearth only)

`hearth-repros/downstream-0.4.8-r2/kindlings/scala2-param-annotations-later-file-notype` (next to this repository's
checkout): `param.annotations` spliced into `List[Any](...)` fails with `class type required but <notype> found` when
the case class is in a file type-checked after the macro call.

## Workaround

None was needed: the failing tests stayed as they were until the fix.
