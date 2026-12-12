#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
PACKAGE_DIR="${ROOT_DIR}/packages/fretboard-thoery"
IOS_APP_DIR="${ROOT_DIR}/ios-app"
APP_DIR="${IOS_APP_DIR}/HarmonicAnalyzer"
LIB_DIR="${APP_DIR}/lib"
INCLUDE_DIR="${APP_DIR}/include"
RESOURCES_DIR="${APP_DIR}/Resources"

BUILD_TARGET="device"
BUILD_XCFRAMEWORK=0

while [ "$#" -gt 0 ]; do
  case "$1" in
    --device)
      BUILD_TARGET="device"
      ;;
    --simulator)
      BUILD_TARGET="simulator"
      ;;
    --xcframework)
      BUILD_XCFRAMEWORK=1
      ;;
    *)
      echo "Usage: $0 [--simulator] [--device] [--xcframework]" >&2
      exit 1
      ;;
  esac
  shift
done

mkdir -p "${LIB_DIR}" "${INCLUDE_DIR}" "${RESOURCES_DIR}"

cp "${PACKAGE_DIR}/bridge/harmonic_bridge.h" "${LIB_DIR}/harmonic_bridge.h"
cp "${PACKAGE_DIR}/data/tonnetz/ammann-beekner-geometry.json" "${RESOURCES_DIR}/ammann-beekner-geometry.json"

OPENBLAS_STAGE="${ROOT_DIR}/build/openblas-ios/${BUILD_TARGET}"
if [ -f "${OPENBLAS_STAGE}/libopenblas.a" ]; then
  cp "${OPENBLAS_STAGE}/libopenblas.a" "${LIB_DIR}/libopenblas.a"
fi
if [ -d "${OPENBLAS_STAGE}/include" ]; then
  mkdir -p "${INCLUDE_DIR}/openblas"
  cp -R "${OPENBLAS_STAGE}/include/." "${INCLUDE_DIR}/openblas/"
fi

if command -v xcodegen >/dev/null 2>&1; then
  (
    cd "${IOS_APP_DIR}"
    xcodegen generate
  )
  PBXPROJ_PATH="${IOS_APP_DIR}/HarmonicAnalyzer.xcodeproj/project.pbxproj"
  if [ -f "${PBXPROJ_PATH}" ]; then
    perl -0pi -e 's/objectVersion = 77;/objectVersion = 60;/g; s/preferredProjectObjectVersion = 77;/preferredProjectObjectVersion = 60;/g' "${PBXPROJ_PATH}"
  fi
fi

cat <<EOF
Prepared iOS staging directories under:
  ${APP_DIR}

Staged assets:
  - harmonic bridge header
  - Ammann-Beekner geometry resource
  - OpenBLAS archive/include tree (when present)

Next step:
  - Run \`ios-stage-sim-libs\` from the devenv shell to stage RTS headers,
    dependency archives, and the optional music21 catalog.

External prerequisites that may still be required:
  1. Provide a cross-built \`libfretboard_ios.a\` via \`IOS_FRETBOARD_LIB_PATH\`,
     or copy it to ${LIB_DIR}/libfretboard_ios.a.
  2. Provide the runtime archives and RTS headers via \`IOS_HSRTS_LIB_PATH\`,
     \`IOS_OPENBLAS_LIB_PATH\`, \`IOS_GMP_LIB_PATH\`, \`IOS_LIBFFI_LIB_PATH\`,
     and \`IOS_GHC_INCLUDE_PATH\`, or copy them into ${LIB_DIR} and ${INCLUDE_DIR}/rts.
  3. If you want nix to stage only the RTS/dependency archives, rerun with
     \`IOS_STAGE_MODE=nix-cross\`. This still does not produce \`libfretboard_ios.a\`.
EOF

if [ "${BUILD_XCFRAMEWORK}" -eq 1 ]; then
  cat <<EOF

XCFramework packaging was requested, but this script only stages inputs.
Create the XCFramework after both device and simulator static libraries exist.
EOF
fi

if [ "$(uname -s)" = "Darwin" ]; then
  cat <<EOF

Note:
  Cabal currently refuses to build native-static foreign libraries on macOS hosts.
  The fretboard-ios stanza is present for cross-compilation, but this helper now
  defaults to a host-Xcode/manual staging flow for the simulator app build.
EOF
fi
