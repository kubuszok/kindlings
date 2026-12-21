#!/usr/bin/env bash
# Checks conventions of the derivation macros that the compiler cannot check, each of which once made a derivation
# silently do something else than the user asked for:
#
#  1. A "use implicit when available" rule searches for the user's instance with `summonUserInstance` /
#     `summonUserInstanceOrFail` (derivation-commons `UserInstances`), never with a bare `summonExprIgnoring`: these
#     fail the derivation when the search was ambiguous or a candidate's macro crashed, where a bare search would
#     derive the type instead and silently ignore the user's instances (kubuszok/kindlings#435). A search that only
#     asks whether an instance exists (`...summonExprIgnoring(...).toEither.isRight`) is allowed.
#  2. Every expansion of a module with a derivation policy passes its result through `referenceDerivationOptInMarker`
#     right before `runToExprOrFail`, so that the opt-in marker which permitted the derivation is referenced by the
#     generated code and `-Wunused` does not report its import (kubuszok/kindlings#438).
#  3. Annotation arguments are read by parameter name with Hearth's `Annotations.parse` (derivation-commons
#     `AnnotationSupport`), never by position with `Annotations.constructorArguments` /
#     `decodedConstructorArguments`: positions break with named arguments and defaults, and dropping their `Left`s
#     made an annotation whose argument could not be evaluated look absent (kubuszok/kindlings#437).
#  4. A derivation reads only the case fields accessible where it expands (derivation-commons
#     `CaseFieldValuesSupport.allCaseFieldValuesAt`, which fails with an error naming an inaccessible field): never
#     `caseFieldValuesAt(..., Anywhere)`, and `productElement` in compile-time code only for tuples / named tuples, or
#     in a rule which first refuses inaccessible fields with `inaccessibleCaseFieldsReason`.
#  5. A collection of expressions is built with one call taking all of them (derivation-commons
#     `FlatNameDispatch.listOf`, or `List(Expr.splice(VarArgs.from(exprs))*)`), never by prepending/appending them one by
#     one to a spliced collection: that nests the generated code once per element, and types with ~100 fields exceed the
#     recursion limit of Scala 3.10.
#
# Usage (from the repository root): scripts/check-macro-conventions.sh
# Exits with 1 when a convention is broken, listing the offending lines.
set -u
failed=0

# 1. user-instance searches in "use implicit" rules
violations=$(grep -rn --include='*UseImplicit*.scala' 'summonExprIgnoring(' -- */src/main 2>/dev/null |
  grep -v '\.toEither\.isRight' |
  grep -v -E '^[^:]+:[0-9]+:[[:space:]]*(\*|/\*\*|//)')
if [ -n "$violations" ]; then
  echo "A \"use implicit\" rule searches with summonExprIgnoring: use summonUserInstanceOrFail (or summonUserInstance and"
  echo "handle UserInstanceSearch.Ambiguous / Crashed), see derivation-commons UserInstances:"
  echo "$violations"
  echo
  failed=1
fi

# 2. the opt-in marker is referenced by every expansion of a module with a derivation policy
for module in $(grep -rl --include='*.scala' 'override protected def derivationOptInMarker' -- */src/main 2>/dev/null |
  cut -d/ -f1 | sort -u); do
  missing=$(grep -rn --include='*.scala' -B1 '^[[:space:]]*\.runToExprOrFail(' -- "$module/src/main" |
    awk '
      /\.runToExprOrFail\(/ { if (prev !~ /referenceDerivationOptInMarker/) print; prev = ""; next }
      { prev = $0 }
    ')
  if [ -n "$missing" ]; then
    echo "$module: runToExprOrFail without .map(referenceDerivationOptInMarker(_)) right before it:"
    echo "$missing"
    echo
    failed=1
  fi
done

# 3. annotation arguments by parameter name
violations=$(grep -rn --include='*.scala' -E 'Annotations\.(decodedC|c)onstructorArguments\(' -- */src/main 2>/dev/null |
  grep -v -E '^[^:]+:[0-9]+:[[:space:]]*(\*|/\*\*|//)')
if [ -n "$violations" ]; then
  echo "Annotation arguments read by position: use AnnotationSupport (getAnnotationStringArg(param, \"name\") & co.)"
  echo "or Annotations.parse(annotation).flatMap(_.argument[A](\"name\")).flatMap(_.valueOrDefault):"
  echo "$violations"
  echo
  failed=1
fi

# 4. case fields read only where they are accessible
violations=$(grep -rn --include='*.scala' -E 'caseFieldValuesAt\([^)]*Anywhere' -- */src/main 2>/dev/null |
  grep -v -E '^[^:]+:[0-9]+:[[:space:]]*(\*|/\*\*|//)')
for file in $(grep -rl --include='*.scala' -E '\.productElement\(' -- */src/main 2>/dev/null | grep '/compiletime/' |
  grep -v -E 'Tuple[A-Za-z]*\.scala$'); do
  if ! grep -q 'inaccessibleCaseFieldsReason' "$file"; then
    violations="$violations
$(grep -n -E '\.productElement\(' "$file" | grep -v -E '^[0-9]+:[[:space:]]*(\*|/\*\*|//)' | sed "s|^|$file:|")"
  fi
done
violations=$(printf '%s' "$violations" | sed '/^$/d')
if [ -n "$violations" ]; then
  echo "Case fields read around their visibility: use allCaseFieldValuesAt (derivation-commons CaseFieldValuesSupport),"
  echo "which fails the derivation for a field not accessible where it expands:"
  echo "$violations"
  echo
  failed=1
fi

# 5. collections of expressions are flat
# (the whole file is matched at once, because scalafmt may put the operator and the splice on different lines)
violations=$(grep -rl --include='*.scala' 'Expr\.quote' -- */src/main 2>/dev/null | sort | xargs perl -0777 -ne '
  while (/(?:(?<!:)::(?!:)|\+:)\s*Expr\s*\.splice\(|Expr\s*\.splice\(\w+\)\s*:\+/g) {
    my $line = 1 + (substr($_, 0, $-[0]) =~ tr/\n//);
    print "$ARGV:$line: ", $& =~ s/\s+/ /gr, "\n";
  }')
if [ -n "$violations" ]; then
  echo "A collection built by adding expressions one by one, which nests the generated code once per element: use"
  echo "listOf(exprs) (derivation-commons FlatNameDispatch) or List(Expr.splice(VarArgs.from(exprs))*):"
  echo "$violations"
  echo
  failed=1
fi

if [ "$failed" -eq 0 ]; then echo "All macro conventions hold."; fi
exit "$failed"
