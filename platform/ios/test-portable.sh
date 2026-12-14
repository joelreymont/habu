#!/bin/sh
set -eu
cd "$(dirname "$0")/../.."
: "${HABU_HB:=$PWD/bin/hb}"
: "${WAMR_INCLUDE:?path to WAMR core/iwasm/include}"
: "${WAMR_LIBRARY:?path to interpreter-only libiwasm.a}"
out=$(mktemp -d "${TMPDIR:-/tmp}/habu-portable.XXXXXX")
trap 'rm -rf "$out"' EXIT
"$HABU_HB" --load tools/hb-build.f -- --target wasm platform/ios/test/portable-session.f -o "$out/valid.wasm"
if "$HABU_HB" --load tools/hb-build.f -- --target wasm platform/ios/test/portable-reject.f -o "$out/invalid.wasm" >"$out/reject" 2>&1; then
    echo "Checker accepted the invalid definition" >&2
    exit 1
fi
grep -q 'E-MISMATCH' "$out/reject"
test ! -e "$out/invalid.wasm"
${CC:-cc} -std=c17 -DHABU_PORTABLE_WAMR -Wall -Wextra -Werror -Iplatform/ios -I"$WAMR_INCLUDE" \
    platform/ios/portable.c platform/ios/dispatch.c platform/ios/test/portable.c "$WAMR_LIBRARY" -lm -lpthread -ldl -o "$out/test"
"$out/test" "$out/valid.wasm" >"$out/result"
sed 's/ *$//' "$out/result" >"$out/actual"
printf '%s\n' 2 4 2 >"$out/expected"
diff -u "$out/expected" "$out/actual"
printf '%s\n' 'Portable Habu: checked definition executed; repeat state retained; separate module isolated; rejected definition not published.'

"$HABU_HB" --load tools/hb-build.f -- --target wasm platform/ios/test/portable-dictionary.f -o "$out/dictionary.wasm"
"$out/test" "$out/dictionary.wasm" --once >"$out/result"
sed 's/ *$//' "$out/result" >"$out/actual"
printf '%s\n' 1 1 1 2 1 0 0 0 1 3 65 67 1 1 2 1 0 3 0 4 11 0 1 >"$out/expected"
diff -u "$out/expected" "$out/actual"
printf '%s\n' 'Portable dictionary: cut hides old occurrence; republish into the same row issues a fresh occurrence.'

"$HABU_HB" --load tools/hb-build.f -- --target wasm platform/ios/test/portable-primitives.f -o "$out/primitives.wasm"
"$out/test" "$out/primitives.wasm" --once >"$out/result"
sed 's/ *$//' "$out/result" >"$out/actual"
printf '%s\n' 42 0 >"$out/expected"
diff -u "$out/expected" "$out/actual"
printf '%s\n' 'Portable callable table: quoted stock multiply and drop invoke through checked callable slots.'

"$HABU_HB" --load tools/hb-build.f -- --target wasm --names platform/ios/test/portable-dispatch.f -o "$out/dispatch.wasm"
python3 platform/ios/test/dispatch-bodies.py "$out/dispatch.wasm" >"$out/dispatch-bodies.h"
${CC:-cc} -std=c17 -DHABU_PORTABLE_WAMR -Wall -Wextra -Werror -Iplatform/ios -I"$out" -I"$WAMR_INCLUDE" \
    platform/ios/portable.c platform/ios/dispatch.c platform/ios/test/dispatch-probe.c \
    "$WAMR_LIBRARY" -lm -lpthread -ldl -o "$out/dispatch-probe"
"$out/dispatch-probe" "$out/dispatch.wasm" >"$out/actual"
printf '%s\n' 30 216 30 >"$out/expected"
diff -u "$out/expected" "$out/actual"
printf '%s\n' 'In-instance dispatch: old/new/old compiler-bound meanings and a static primitive share one stack.'

"$HABU_HB" --load platform/ios/test/dispatch-driver.f -- --target wasm --names \
    platform/ios/test/portable-dispatch.f -o "$out/dispatch-import.wasm"
python3 platform/ios/test/dispatch-bodies.py "$out/dispatch-import.wasm" >"$out/dispatch-bodies.h"
${CC:-cc} -std=c17 -DHABU_PORTABLE_WAMR -Wall -Wextra -Werror -Iplatform/ios -I"$out" -I"$WAMR_INCLUDE" \
    platform/ios/portable.c platform/ios/dispatch.c platform/ios/test/dispatch-probe.c \
    "$WAMR_LIBRARY" -lm -lpthread -ldl -o "$out/dispatch-import"
"$out/dispatch-import" "$out/dispatch-import.wasm" --from-guest >"$out/actual"
printf '%s\n' 30 216 12 -16 >"$out/expected"
diff -u "$out/expected" "$out/actual"
printf '%s\n' 'Guest dispatch import: the emitted Habu wrapper reaches the owner-selected bodies and the original static table.'

"$HABU_HB" --load tools/hb-build.f -- --target wasm --names \
    platform/ios/test/portable-dispatch.f -o "$out/dispatch-warm.wasm"
cmp "$out/dispatch.wasm" "$out/dispatch-warm.wasm"
printf '%s\n' 'Standalone Wasm cold/warm bytes are identical after a host-dispatch build.'

"$HABU_HB" --load tools/hb-build.f -- --target wasm platform/ios/test/portable-target.f -o "$out/target.wasm"
"$out/test" "$out/target.wasm" --once >"$out/target.out"
printf '%s\n' wasm32-unknown-unknown >"$out/target.wanted"
cmp "$out/target.out" "$out/target.wanted"
