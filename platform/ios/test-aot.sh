#!/bin/sh
set -eu
cd "$(dirname "$0")/../.."
out=$(mktemp -d "${TMPDIR:-/tmp}/habu-aot-test.XXXXXX")
trap 'rm -rf "$out"' EXIT
platform/ios/build-aot.sh "$out"
cat >"$out/test.c" <<'C'
#include "runner.h"
#include <stdio.h>
static void output(void *file, const unsigned char *data, size_t count) {
    fwrite(data, 1, count, file);
}
int main(void) { return habu_run_bundled(output, stdout); }
C
${CC:-cc} -O1 -DWASM_RT_USE_MMAP=0 -DWASM_RT_SKIP_SIGNAL_RECOVERY=1 \
    -Iplatform/ios -I"$out" platform/ios/runner.c "$out"/test.c "$out"/habu.c \
    "$out"/wasm-rt-impl.c "$out"/wasm-rt-mem-impl.c -lm -o "$out/test"
"$out/test" >"$out/raw"
sed 's/ *$//' "$out/raw" >"$out/actual"
cat >"$out/expected" <<'EXPECTED'
Habu checked and compiled this program.
6 factorial = 720
64-bit cells: 1099511627776
EXPECTED
diff -u "$out/expected" "$out/actual"
cat "$out/actual"
