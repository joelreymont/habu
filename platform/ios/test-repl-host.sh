#!/bin/sh
# Verify the non-terminal driver against the actual desktop engine and checker.
set -eu
cd "$(dirname "$0")/../.."
: "${HABU_HB:=$PWD/bin/hb}"
out=$(mktemp -d "${TMPDIR:-/tmp}/habu-repl-host.XXXXXX")
trap 'rm -rf "$out"' EXIT
"$HABU_HB" --load tools/hb-build.f -- --engine -o "$out/hb"
"$out/hb" --load platform/ios/test/repl-host.f >"$out/stdout" 2>"$out/stderr"
grep -vx ' ok' "$out/stdout" >"$out/values"
printf '%s\n' 81 49 12 22 24 0 >"$out/expected"
diff -u "$out/expected" "$out/values"
sed -n 's/^error\[\([^]]*\)\]:.*/\1/p' "$out/stderr" >"$out/diagnostics"
printf '%s\n' E-DUPLICATE-DEFINITION E-MISMATCH E-UNDEFINED >"$out/expected"
diff -u "$out/expected" "$out/diagnostics"
test "$(grep -c '^?$' "$out/stderr")" -eq 4
HABU_UNDER_TEST="$out/hb" "$out/hb" --load test/repl-open-definition.f
