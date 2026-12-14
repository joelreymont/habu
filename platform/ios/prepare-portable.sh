#!/bin/sh
# Stage an interpreter-only WAMR library for the selected iOS SDK.
set -eu
cd "$(dirname "$0")/../.."
: "${WAMR_SOURCE:?absolute path to unpacked WAMR 2.4.6 source}"
: "${HABU_HB:=$PWD/bin/hb}"
sdk=${1:?SDK name required}
arch=${2:?architecture required}
case "$arch" in
    arm64) target=AARCH64 ;;
    x86_64) target=X86_64 ;;
    *) echo "Unsupported architecture: $arch" >&2; exit 2 ;;
esac
out="$PWD/platform/ios/generated"
mkdir -p "$out"
stage=$(mktemp -d "${TMPDIR:-/tmp}/habu-ios-wamr.XXXXXX")
trap 'rm -rf "$stage"' EXIT
cmake -S platform/ios/wamr -B "$stage/build" \
    -DWAMR_ROOT_DIR="$WAMR_SOURCE" -DHABU_WAMR_PLATFORM=darwin -DHABU_WAMR_TARGET="$target" \
    -DCMAKE_SYSTEM_NAME=iOS -DCMAKE_OSX_SYSROOT="$(xcrun --sdk "$sdk" --show-sdk-path)" \
    -DCMAKE_OSX_ARCHITECTURES="$arch" -DCMAKE_OSX_DEPLOYMENT_TARGET=17.0 -DCMAKE_BUILD_TYPE=Release
cmake --build "$stage/build" --parallel
"$HABU_HB" --load tools/hb-build.f -- --target wasm platform/ios/example.f -o "$stage/habu.wasm"
# C byte array goes in the signed app as data; it is never mapped executable.
xxd -i -n habu_bytecode "$stage/habu.wasm" >"$out/habu-bytecode.h"
for c in habu.c wasm-rt-impl.c wasm-rt-mem-impl.c; do
    printf '/* Not used when using the interpreter backend. */\n' >"$out/$c"
done
cp "$WAMR_SOURCE"/core/iwasm/include/*.h "$out/"
cp "$stage/build/libhabu_wamr.a" "$out/"
