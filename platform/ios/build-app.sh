#!/bin/sh
set -eu
cd "$(dirname "$0")/../.."
if [ "$(uname -s)" != Darwin ] || ! xcrun --sdk iphonesimulator --show-sdk-path >/dev/null 2>&1; then
    echo "Install full Xcode and select it with xcode-select; command-line tools alone do not include iOS." >&2
    exit 1
fi
platform/ios/build-aot.sh
exec xcodebuild -project platform/ios/Habu.xcodeproj -scheme Habu \
    -sdk iphonesimulator -configuration Debug CODE_SIGNING_ALLOWED=NO build "$@"
