#!/bin/sh
set -eu
cd "$(dirname "$0")/../.."
sdk=iphonesimulator
destination='generic/platform=iOS Simulator'
case ${1:-} in
    --simulator) shift ;;
    --device) sdk=iphoneos; destination='generic/platform=iOS'; shift ;;
esac
portable=no
if [ "${1:-}" = --portable ]; then portable=yes; shift; fi
team=
case ${1:-} in
    --sign)
        [ "$sdk" = iphoneos ] && [ "$#" -ge 2 ] && [ -n "$2" ] || {
            echo "Usage: $0 --device [--portable] --sign DEVELOPMENT_TEAM [xcodebuild arguments]" >&2
            exit 2
        }
        team=$2; shift 2 ;;
esac
if [ "$(uname -s)" != Darwin ] || ! xcrun --sdk "$sdk" --show-sdk-path >/dev/null 2>&1; then
    echo "Need full Xcode with the $sdk SDK; Command Line Tools alone do not include it." >&2
    exit 1
fi
if [ "$portable" = yes ]; then
    arch=$(uname -m)
    if [ "$sdk" = iphoneos ]; then arch=arm64; fi
    platform/ios/prepare-portable.sh "$sdk" "$arch"
    set -- "ARCHS=$arch" 'OTHER_CFLAGS=-DHABU_PORTABLE_WAMR' \
        'OTHER_LDFLAGS=$(SRCROOT)/generated/libhabu_wamr.a' "$@"
else
    platform/ios/build-aot.sh
fi
if [ "$sdk" = iphoneos ]; then
    set -- ARCHS=arm64 "$@"
fi
if [ -n "$team" ]; then
    set -- CODE_SIGNING_ALLOWED=YES "DEVELOPMENT_TEAM=$team" "$@"
else
    set -- CODE_SIGNING_ALLOWED=NO "$@"
fi
exec xcodebuild -project platform/ios/Habu.xcodeproj -scheme Habu \
    -sdk "$sdk" -destination "$destination" -configuration Debug build "$@"
