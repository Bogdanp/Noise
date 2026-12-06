#!/usr/bin/env bash

set -euo pipefail

usage() {
    echo "usage: $0 LIBFFI_SRC iPhoneOS|iPhoneSimulator PREFIX"
    exit 1
}

if [ "$#" -ne 3 ]; then
    usage
fi

SRC="$(cd "$1" && pwd)"
PLATFORM="$2"
PREFIX="$3"
MIN_VERSION="16.0"

case "$PLATFORM" in
    "iPhoneOS")
        SDK="iphoneos"
        TARGET="arm64-apple-ios$MIN_VERSION"
        ;;
    "iPhoneSimulator")
        SDK="iphonesimulator"
        TARGET="arm64-apple-ios$MIN_VERSION-simulator"
        ;;
    *)
        usage
        ;;
esac

if [ ! -x "$SRC/configure" ]; then
    (cd "$SRC" && ./autogen.sh)
fi

BUILD="$(mktemp -d)"
trap 'rm -rf "$BUILD"' EXIT

cd "$BUILD"
"$SRC/configure" \
    --host=aarch64-apple-darwin \
    --build="$(uname -m)-apple-darwin" \
    --prefix="$PREFIX" \
    --libdir="$PREFIX" \
    --includedir="$PREFIX/include/ffi" \
    --enable-static \
    --disable-shared \
    --disable-docs \
    --disable-multi-os-directory \
    CC="$(xcrun -sdk "$SDK" -f clang) -target $TARGET -isysroot $(xcrun -sdk "$SDK" --show-sdk-path)"
make -j"$(sysctl -n hw.ncpu)"
make install
