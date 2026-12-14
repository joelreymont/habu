#!/bin/sh
# Produce all native compilation inputs without requiring an Apple SDK.
set -eu
cd "$(dirname "$0")/../.."
: "${HABU_HB:=$PWD/bin/hb}"
: "${WABT_PREFIX:=$(brew --prefix wabt 2>/dev/null || printf /usr)}"
: "${WASM2C:=$WABT_PREFIX/bin/wasm2c}"
out=${1:-platform/ios/generated}
source=${2:-platform/ios/example.f}
support=$WABT_PREFIX/share/wabt/wasm2c
headers=$WABT_PREFIX/include
if [ ! -x "$HABU_HB" ] || [ ! -x "$WASM2C" ] || [ ! -f "$support/wasm-rt-impl.c" ]; then
    echo "Need a trusted host hb (HABU_HB) and WABT's wasm2c/runtime (WABT_PREFIX)." >&2
    exit 1
fi
mkdir -p "$out"
stage=$(mktemp -d "${TMPDIR:-/tmp}/habu-aot.XXXXXX")
trap 'rm -rf "$stage"' EXIT
"$HABU_HB" --load tools/hb-build.f -- --target wasm "$source" -o "$stage/habu.wasm"
"$WASM2C" "$stage/habu.wasm" -n habu -o "$stage/habu.c"
# These sources and headers must be from the same WABT release as wasm2c.
cp "$headers"/wasm-rt*.h "$support"/wasm-rt-impl.[ch] "$stage/"
if [ -f "$support/wasm-rt-mem-impl.c" ]; then
    cp "$support"/wasm-rt-mem-impl.c "$support"/*.inc "$stage/"
else
    # Older WABT keeps memory support in wasm-rt-impl.c.
    printf '/* No separate memory runtime in this release. */\n' >"$stage/wasm-rt-mem-impl.c"
fi
cp "$stage"/* "$out/"
