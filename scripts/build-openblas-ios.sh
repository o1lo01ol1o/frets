#!/usr/bin/env bash
set -euo pipefail

OPENBLAS_VERSION="${OPENBLAS_VERSION:-0.3.27}"
IOS_MIN_VERSION="${IOS_MIN_VERSION:-16.0}"
TARGET_ARCH="${TARGET_ARCH:-arm64}"
PLATFORM="${1:---device}"

case "${PLATFORM}" in
  --device)
    SDK_NAME="iphoneos"
    TARGET_TRIPLE="${TARGET_ARCH}-apple-ios${IOS_MIN_VERSION}"
    BUILD_SUFFIX="device"
    ;;
  --simulator)
    SDK_NAME="iphonesimulator"
    TARGET_TRIPLE="${TARGET_ARCH}-apple-ios${IOS_MIN_VERSION}-simulator"
    BUILD_SUFFIX="simulator"
    ;;
  *)
    echo "Usage: $0 [--device|--simulator]" >&2
    exit 1
    ;;
esac

ROOT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
BUILD_DIR="${ROOT_DIR}/build/openblas-ios/${BUILD_SUFFIX}"
SDK_PATH="$(xcrun --sdk "${SDK_NAME}" --show-sdk-path)"
CC="$(xcrun --sdk "${SDK_NAME}" --find clang)"
AR="$(xcrun --find ar)"
RANLIB="$(xcrun --find ranlib)"
ARCHIVE="OpenBLAS-${OPENBLAS_VERSION}.tar.gz"
SOURCE_DIR="${BUILD_DIR}/OpenBLAS-${OPENBLAS_VERSION}"

mkdir -p "${BUILD_DIR}"
cd "${BUILD_DIR}"

if [ ! -f "${ARCHIVE}" ]; then
  curl -LO "https://github.com/OpenMathLib/OpenBLAS/releases/download/v${OPENBLAS_VERSION}/${ARCHIVE}"
fi

if [ ! -d "${SOURCE_DIR}" ]; then
  tar xzf "${ARCHIVE}"
fi

cd "${SOURCE_DIR}"

make TARGET=ARMV8 \
     CC="${CC}" \
     HOSTCC=clang \
     AR="${AR}" \
     RANLIB="${RANLIB}" \
     CFLAGS="-target ${TARGET_TRIPLE} -isysroot ${SDK_PATH} -fembed-bitcode" \
     NOFORTRAN=1 \
     NO_LAPACKE=1 \
     USE_THREAD=0 \
     USE_OPENMP=0 \
     ONLY_CBLAS=1 \
     NO_SHARED=1 \
     libs

cp libopenblas.a "${BUILD_DIR}/"
rm -rf "${BUILD_DIR}/include"
cp -R include "${BUILD_DIR}/include"

echo "OpenBLAS staged at ${BUILD_DIR}"
