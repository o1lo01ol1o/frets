# iOS Platform Target Specification

## Fretboard Theory — Haskell-to-Swift via C-ABI

### 1. Overview

Add an iOS platform target to the fretboard-thoery project by:

1. Exposing the Haskell library's analysis functions through a C-ABI foreign export layer
2. Cross-compiling the Haskell library (and its OpenBLAS dependency) to a static library targeting `aarch64-apple-ios`
3. Building a SwiftUI iOS app that links the static library and calls through a C bridge
4. Configuring Xcode (via XcodeGen) and the simulator build environment

The existing Servant/TypeScript stack is **unchanged** — the iOS target is an additional consumer of the same Haskell library.

---

### 2. Architecture

```
┌──────────────────────────────────────────────────┐
│                  SwiftUI App                     │
│  (HarmonicBridge.swift — polls bridge, updates   │
│   @Observable state, drives SwiftUI views)       │
└──────────────┬───────────────────────────────────┘
               │ import CHarmonicBridge
               ▼
┌──────────────────────────────────────────────────┐
│              C Bridge Layer                       │
│  bridge/harmonic_bridge.h  — public C-ABI API    │
│  bridge/harmonic_bridge.c  — RTS init, JSON      │
│     marshalling wrappers, memory helpers         │
└──────────────┬───────────────────────────────────┘
               │ calls foreign-exported Haskell fns
               ▼
┌──────────────────────────────────────────────────┐
│        Haskell Foreign Export Module              │
│  src/Data/HarmonicAnalysis/FFI.hs                │
│  (foreign export ccall for each endpoint)        │
└──────────────┬───────────────────────────────────┘
               │ uses
               ▼
┌──────────────────────────────────────────────────┐
│        Existing Library Modules                   │
│  Data.HarmonicAnalysis, Fretboard, Chord,        │
│  Data.Tonnetz.*, Data.MusicXML.*                 │
└──────────────┬───────────────────────────────────┘
               │ links
               ▼
┌──────────────────────────────────────────────────┐
│        Static Libraries (aarch64-apple-ios)       │
│  libfretboard_ios.a   (Haskell app + bridge)     │
│  libHSrts.a           (GHC RTS, static)          │
│  libopenblas.a        (OpenBLAS for iOS)          │
│  libgmp.a             (or mini-gmp)              │
│  libffi.a             (libffi for iOS)           │
└──────────────────────────────────────────────────┘
```

### 3. Component Specifications

---

#### 3.1 Haskell Foreign Export Module

**File:** `packages/fretboard-thoery/src/Data/HarmonicAnalysis/FFI.hs`

This module re-exports the library's core analysis functions with `foreign export ccall` declarations. All functions accept and return C-compatible types — specifically `CString` for JSON payloads and `CInt` for status codes.

**Design principle:** JSON-in, JSON-out. Rather than marshalling individual Haskell ADTs to C structs, each exported function accepts a JSON-encoded `CString` request and returns a JSON-encoded `CString` response. This:
- Minimizes the number of foreign exports needed (one per endpoint, not one per type)
- Reuses the existing Aeson `FromJSON`/`ToJSON` instances already defined in the server
- Matches the same request/response contract the TypeScript frontend uses

**Exported functions** (mirroring the Servant API):

| C symbol | Haskell type | Maps to server endpoint |
|----------|-------------|------------------------|
| `hs_analyze` | `CString -> IO CString` | `POST /analyze` |
| `hs_voice_leading` | `CString -> IO CString` | `POST /voice-leading` |
| `hs_scale_notes` | `CString -> IO CString` | `POST /scale-notes` |
| `hs_fretboard_occurrences` | `CString -> IO CString` | `POST /fretboard/occurrences` |
| `hs_fretboard_chord_names` | `CString -> IO CString` | `POST /fretboard/chord-names` |
| `hs_fretboard_optimal_tuning` | `CString -> IO CString` | `POST /fretboard/optimal-tuning` |
| `hs_tonnetz_options` | `IO CString` | `GET /tonnetz/options` |
| `hs_tonnetz_tiling` | `CString -> IO CString` | `POST /tonnetz/tiling` |
| `hs_tonnetz_recording_render` | `CString -> IO CString` | `POST /tonnetz/recording/render` |
| `hs_musicxml_search` | `CString -> IO CString` | `POST /musicxml/search` |
| `hs_musicxml_lookup` | `CString -> IO CString` | `POST /musicxml/lookup` |
| `hs_musicxml_render` | `CString -> IO CString` | `POST /musicxml/render` |

**Pattern for each export:**

```haskell
foreign export ccall hs_analyze :: CString -> IO CString

hs_analyze :: CString -> IO CString
hs_analyze reqPtr = do
  reqBS <- BS.packCString reqPtr
  case Aeson.eitherDecodeStrict' reqBS of
    Left err  -> newCString $ encode $ errorResponse err
    Right req -> do
      result <- try $ evaluate . force $ handleAnalyze req
      case result of
        Left (e :: SomeException) -> newCString $ encode $ errorResponse (show e)
        Right resp -> newCString $ encode resp
```

**Memory contract:** Each `hs_*` function returns a `malloc`'d `CString`. The caller (C bridge) is responsible for calling `free()` on the returned pointer.

**Shared handler extraction:** The handler logic currently lives in `harmonic-function-server.hs` as `Handler` monad actions. These need to be refactored into pure/IO functions in a shared module (e.g., `Data.HarmonicAnalysis.Handlers`) that both the Servant server and the FFI module can call. The JSON request/response types also need extraction from the server file into a shared types module.

**Required refactoring:**
1. Extract `AnalyzeRequest`, `AnalyzeResponse`, `VoiceLeadingRequest`, etc. from `harmonic-function-server.hs` into `Data.HarmonicAnalysis.API.Types`
2. Extract handler logic (e.g., `postAnalyze`, `postVoiceLeading`) from the `Handler` monad into pure functions in `Data.HarmonicAnalysis.API.Handlers`
3. The Servant server re-imports from these shared modules (no behavior change)
4. The FFI module imports from these same shared modules

---

#### 3.2 C Bridge Layer

**Files:**
- `bridge/harmonic_bridge.h` — public header (C-ABI declarations)
- `bridge/harmonic_bridge.c` — RTS lifecycle, resource initialization, convenience wrappers

**Responsibilities:**

**RTS lifecycle management:**
```c
#include <HsFFI.h>

// Called once at app launch (from Swift, before any hs_* call)
int harmonic_bridge_init(void);   // calls hs_init_with_rtsopts()

// Called at app termination
void harmonic_bridge_shutdown(void);  // calls hs_exit()
```

Unlike the Well-Typed blog (which uses `hs_init(NULL, NULL)`), we need `hs_init_with_rtsopts` to pass RTS flags — specifically `-N` for parallel GC and a capped heap size appropriate for mobile.

**Resource initialization:**
```c
// Load Ammann-Beekner geometry + music21 catalog from bundled paths.
// Must be called after harmonic_bridge_init() and before analysis calls.
// Takes the app bundle resource path as argument.
int harmonic_bridge_load_resources(const char *bundle_resource_path);
```

The `ServerContext` (geometry faces + catalog) currently loaded in `main` needs to be loaded once and stored in a module-level `IORef` or `MVar` accessible to the FFI exports.

**Endpoint wrappers** (thin pass-through to Haskell exports):
```c
// Each returns a malloc'd JSON string. Caller must free().
char* harmonic_bridge_analyze(const char* json_request);
char* harmonic_bridge_voice_leading(const char* json_request);
char* harmonic_bridge_scale_notes(const char* json_request);
char* harmonic_bridge_fretboard_occurrences(const char* json_request);
char* harmonic_bridge_fretboard_chord_names(const char* json_request);
char* harmonic_bridge_fretboard_optimal_tuning(const char* json_request);
char* harmonic_bridge_tonnetz_options(void);
char* harmonic_bridge_tonnetz_tiling(const char* json_request);
char* harmonic_bridge_tonnetz_recording_render(const char* json_request);
char* harmonic_bridge_musicxml_search(const char* json_request);
char* harmonic_bridge_musicxml_lookup(const char* json_request);
char* harmonic_bridge_musicxml_render(const char* json_request);
```

**Memory helper:**
```c
void harmonic_bridge_free(char* ptr);  // free() wrapper for Swift callers
```

---

#### 3.3 Cabal Foreign Library Stanza

Add to `packages/fretboard-thoery/fretboard-thoery.cabal`:

```cabal
foreign-library fretboard-ios
  type:             native-static
  hs-source-dirs:   ffi
  other-modules:    Data.HarmonicAnalysis.FFI
  c-sources:        bridge/harmonic_bridge.c
  include-dirs:     bridge
  install-includes: harmonic_bridge.h
  build-depends:
    , base
    , aeson
    , bytestring
    , fretboard-thoery
    , deepseq
    , containers
    , mod
    , text
  ghc-options:      -stubdir=ios-include -static
  default-language: Haskell2010
```

**Key points:**
- `type: native-static` produces a `.a` archive (not `.dylib`) — required for iOS
- `-stubdir=ios-include` outputs the GHC-generated stub headers to a known location
- The stub header (`Data_HarmonicAnalysis_FFI_stub.h`) plus `harmonic_bridge.h` form the public C interface

---

#### 3.4 Cross-Compilation: OpenBLAS for iOS

The `hmatrix` library requires BLAS/LAPACK. On iOS, we need a statically-compiled OpenBLAS for `aarch64-apple-ios`.

**Approach:** Cross-compile OpenBLAS from source using Xcode's clang.

**Build script:** `scripts/build-openblas-ios.sh`

```bash
#!/usr/bin/env bash
set -euo pipefail

OPENBLAS_VERSION="0.3.27"
TARGET_ARCH="arm64"
IOS_MIN_VERSION="16.0"
BUILD_DIR="$(pwd)/build/openblas-ios"
SDK_PATH=$(xcrun --sdk iphoneos --show-sdk-path)
CC=$(xcrun --sdk iphoneos --find clang)

# For simulator:
# SDK_PATH=$(xcrun --sdk iphonesimulator --show-sdk-path)
# Add -target arm64-apple-ios${IOS_MIN_VERSION}-simulator

mkdir -p "$BUILD_DIR"
cd "$BUILD_DIR"

# Download and extract
curl -LO "https://github.com/OpenMathLib/OpenBLAS/releases/download/v${OPENBLAS_VERSION}/OpenBLAS-${OPENBLAS_VERSION}.tar.gz"
tar xzf "OpenBLAS-${OPENBLAS_VERSION}.tar.gz"
cd "OpenBLAS-${OPENBLAS_VERSION}"

make TARGET=ARMV8 \
     CC="$CC" \
     HOSTCC=clang \
     AR="$(xcrun --find ar)" \
     RANLIB="$(xcrun --find ranlib)" \
     CFLAGS="-target ${TARGET_ARCH}-apple-ios${IOS_MIN_VERSION} -isysroot ${SDK_PATH} -fembed-bitcode" \
     NOFORTRAN=1 \
     NO_LAPACKE=1 \
     USE_THREAD=0 \
     USE_OPENMP=0 \
     ONLY_CBLAS=1 \
     NO_SHARED=1 \
     libs

# Output: libopenblas.a in the current directory
cp libopenblas.a "$BUILD_DIR/"
cp -r include "$BUILD_DIR/include"
```

**Key flags:**
- `USE_THREAD=0` — iOS doesn't benefit from OpenBLAS threading (GCD is preferred)
- `NO_SHARED=1` — static library only
- `NOFORTRAN=1` — skip Fortran (not available in Xcode toolchain)
- `TARGET=ARMV8` — ARM64 (all modern iOS devices)

**Simulator variant:** Same script but with `-target arm64-apple-ios16.0-simulator` and `--sdk iphonesimulator`. Consider producing an XCFramework that bundles both device and simulator slices.

---

#### 3.5 Cross-Compilation: GHC for iOS

This is the most complex and highest-risk component. GHC does not ship official iOS cross-compiler binaries.

**Options (in order of preference):**

**Option A: GHC's built-in cross-compilation (GHC 9.8+)**

GHC 9.8 has improved cross-compilation support. The approach:

1. Build a GHC cross-compiler targeting `aarch64-apple-ios` using Nix or `hadrian`:
   ```
   ./configure --target=aarch64-apple-ios \
     --with-intree-gmp \
     --with-system-libffi
   ```
2. Use this cross-GHC to compile the `fretboard-ios` foreign library stanza
3. This produces `libfretboard_ios.a` plus the GHC RTS static lib

**Nix overlay for cross-GHC:**
```nix
# In flake.nix, add an iOS cross-compilation target
pkgsCross = import nixpkgs {
  system = "aarch64-darwin";
  crossSystem = {
    config = "aarch64-apple-ios";
    useiOSPrebuilt = true;
  };
};
ghcCross = pkgsCross.haskell.compiler.ghc98;
```

**Option B: Compile Haskell to C via GHC's `-fvia-C` or unregisterised backend, then cross-compile the C**

Similar to what the reference project (`idris-poly-tp-ssa`) does with Idris's RefC backend:
1. Use GHC's C backend (`-fvia-C` / unregisterised) to emit C from Haskell
2. Cross-compile the emitted C with Xcode's clang for iOS

This is more fragile and loses GHC optimizations but avoids needing a cross-GHC. Not recommended as primary approach but serves as a fallback.

**Option C: Use the GHC WASM backend + wasm2c**

Emerging but immature. Not recommended for production at this time.

**Recommended: Option A.** The Nix infrastructure already supports Darwin and GHC 9.8. Building a cross-compiler is the most maintainable path.

**Static libraries required for linking:**

| Library | Source | Notes |
|---------|--------|-------|
| `libfretboard_ios.a` | Compiled from foreign-library stanza | Haskell code + C bridge |
| `libHSrts.a` | GHC cross-compiler RTS | Static RTS (`-optl-static`) |
| `libHSbase-*.a` | GHC cross-compiler | `base` package static lib |
| `libHSghc-prim-*.a` | GHC cross-compiler | GHC primitives |
| `libopenblas.a` | Cross-compiled (§3.4) | BLAS/LAPACK |
| `libgmp.a` | Cross-compiled or mini-gmp | Big integer support |
| `libffi.a` | Cross-compiled or system | Foreign function interface |
| `libiconv.a` | iOS SDK (system) | Character encoding |

**GMP consideration:** Like the reference project, consider using mini-gmp instead of full GMP for iOS. mini-gmp is a single-file implementation bundled with GMP and avoids cross-compilation complexity. GHC can be configured with `--with-intree-gmp` to use its bundled GMP (which includes mini-gmp).

---

#### 3.6 Swift Integration Layer

**File:** `ios-app/HarmonicAnalyzer/HarmonicBridge.swift`

**Pattern:** Follow the reference project's `IdrisBridge.swift` — launch Haskell on a background thread, communicate via the C bridge.

```swift
import Foundation
import CHarmonicBridge

@Observable
final class HarmonicBridge {
    // Published state that SwiftUI views observe
    var analysisResult: AnalyzeResponse?
    var voiceLeadingResult: VoiceLeadingResponse?
    var tonnetzOptions: TonnetzOptionsResponse?
    var isInitialized = false
    var error: String?

    private let queue = DispatchQueue(label: "haskell-rts", qos: .userInitiated)

    init() {
        queue.async { [weak self] in
            let ok = harmonic_bridge_init()
            guard ok != 0 else {
                DispatchQueue.main.async { self?.error = "RTS init failed" }
                return
            }
            let bundlePath = Bundle.main.resourcePath!
            let resOk = harmonic_bridge_load_resources(bundlePath)
            guard resOk != 0 else {
                DispatchQueue.main.async { self?.error = "Resource load failed" }
                return
            }
            DispatchQueue.main.async { self?.isInitialized = true }
        }
    }

    func analyze(request: AnalyzeRequest) {
        queue.async { [weak self] in
            let json = try! JSONEncoder().encode(request)
            let cStr = json.withUnsafeBytes { ptr in
                String(cString: ptr.bindMemory(to: CChar.self).baseAddress!)
            }
            guard let resultPtr = harmonic_bridge_analyze(cStr) else { return }
            let resultStr = String(cString: resultPtr)
            harmonic_bridge_free(resultPtr)

            if let data = resultStr.data(using: .utf8),
               let response = try? JSONDecoder().decode(AnalyzeResponse.self, from: data) {
                DispatchQueue.main.async { self?.analysisResult = response }
            }
        }
    }

    // ... similar methods for each endpoint

    deinit {
        harmonic_bridge_shutdown()
    }
}
```

**Swift Codable types:** Define Swift `struct`s that mirror the JSON request/response types. These are the same shapes the TypeScript frontend uses, making the TypeScript type definitions a reliable reference.

**Threading model:**
- GHC RTS runs on a dedicated `DispatchQueue` (serial, `.userInitiated` QoS)
- All `hs_*` calls are dispatched to this queue
- Results are published back to the main thread for SwiftUI observation
- Unlike the reference project's 30Hz polling loop, we use a simpler request/response pattern (no continuous render loop needed)

**RTS stack size:** Set the Haskell thread stack to 8MB (matching reference project) to handle deep recursion in Viterbi pathfinding:
```swift
let thread = Thread {
    harmonic_bridge_init()
    // ...
}
thread.stackSize = 8 * 1024 * 1024
thread.start()
```

---

#### 3.7 Xcode Project Configuration

**Tooling:** Use [XcodeGen](https://github.com/yonaskolb/XcodeGen) to generate the `.xcodeproj` from a declarative `project.yml`, following the reference project's approach.

**File:** `ios-app/project.yml`

```yaml
name: HarmonicAnalyzer
options:
  bundleIdPrefix: com.arity
  deploymentTarget:
    iOS: "16.0"

targets:
  HarmonicAnalyzer:
    type: application
    platform: iOS
    sources:
      - path: HarmonicAnalyzer
    settings:
      base:
        SWIFT_VERSION: "5.9"
        PRODUCT_BUNDLE_IDENTIFIER: com.arity.harmonic-analyzer
        INFOPLIST_FILE: HarmonicAnalyzer/Info.plist
        OTHER_LDFLAGS:
          - "-lfretboard_ios"
          - "-lHSrts"
          - "-lopenblas"
          - "-lgmp"
          - "-lffi"
          - "-liconv"
          - "-lc++"
        LIBRARY_SEARCH_PATHS:
          - "$(PROJECT_DIR)/HarmonicAnalyzer/lib"
        HEADER_SEARCH_PATHS:
          - "$(PROJECT_DIR)/HarmonicAnalyzer/include"
          - "$(PROJECT_DIR)/HarmonicAnalyzer/include/rts"
        SWIFT_INCLUDE_PATHS:
          - "$(PROJECT_DIR)"
```

**SPM Package.swift** (alternative to or alongside project.yml):

```swift
// ios-app/Package.swift
let package = Package(
    name: "HarmonicAnalyzer",
    platforms: [.iOS(.v16)],
    targets: [
        .systemLibrary(
            name: "CHarmonicBridge",
            path: "HarmonicAnalyzer/lib",
            pkgConfig: nil,
            providers: nil
        ),
        .executableTarget(
            name: "HarmonicAnalyzer",
            dependencies: ["CHarmonicBridge"],
            path: "HarmonicAnalyzer"
        ),
    ]
)
```

**Module map** (`ios-app/HarmonicAnalyzer/lib/module.modulemap`):

```
module CHarmonicBridge {
    umbrella header "harmonic_bridge.h"
    link "fretboard_ios"
    link "openblas"
    link "gmp"
    export *
}
```

**Installed artifacts** (populated by build script before Xcode build):

```
ios-app/HarmonicAnalyzer/lib/
├── module.modulemap
├── harmonic_bridge.h
├── libfretboard_ios.a
├── libHSrts.a
├── libopenblas.a
├── libgmp.a
└── libffi.a

ios-app/HarmonicAnalyzer/include/
├── HsFFI.h              (from GHC RTS)
├── Rts.h                (from GHC RTS)
└── rts/                  (GHC RTS headers)
```

**Bundled data files:**
- `ammann-beekner-geometry.json` — added to Xcode target as a resource
- Music21 catalog — either bundled (large: 351MB) or downloaded on first launch. **Recommendation:** Do NOT bundle the full catalog. Instead, expose a subset or provide on-demand download. For MVP, the MusicXML endpoints can be deferred (see §5).

---

#### 3.8 Build Scripts

**File:** `scripts/build-ios.sh` — orchestrates the full pipeline

```
Usage: scripts/build-ios.sh [--simulator] [--device] [--xcframework]

Stages:
  1. Cross-compile OpenBLAS for target (§3.4)
  2. Cross-compile GMP (or build mini-gmp) for target
  3. Build Haskell foreign library with cross-GHC
  4. Assemble static libraries into ios-app/HarmonicAnalyzer/lib/
  5. Copy headers into ios-app/HarmonicAnalyzer/include/
  6. Generate Xcode project (xcodegen)
  7. Build with xcodebuild
```

**File:** `scripts/gen-xcodeproj.sh`

```bash
#!/usr/bin/env bash
cd ios-app
xcodegen generate
# Patch objectVersion for Xcode compatibility (per reference project)
sed -i '' 's/objectVersion = [0-9]*/objectVersion = 56/' \
    HarmonicAnalyzer.xcodeproj/project.pbxproj
```

**Simulator vs device:**
- Simulator: `-target arm64-apple-ios16.0-simulator`, `--sdk iphonesimulator`
- Device: `-target arm64-apple-ios16.0`, `--sdk iphoneos`
- XCFramework: bundle both into a single `.xcframework` for distribution

---

#### 3.9 Nix Integration

Extend `flake.nix` to provide the cross-compilation toolchain:

```nix
# Addition to perSystem
iosBuildInputs = [
  pkgs.xcodegen
  pkgs.xcbuild  # or rely on system Xcode
];

# Cross-compiled OpenBLAS for iOS
openblasIOS = pkgs.stdenv.mkDerivation {
  name = "openblas-ios";
  src = pkgs.fetchurl { /* OpenBLAS tarball */ };
  buildPhase = ''
    make TARGET=ARMV8 CC=... NOFORTRAN=1 NO_SHARED=1 USE_THREAD=0 libs
  '';
  # ...
};

scripts.build-ios.exec = ''
  bash scripts/build-ios.sh "$@"
'';
```

**Note:** Nix's Darwin sandbox may conflict with Xcode SDK access. The build script may need to run outside the Nix sandbox (`--impure`) or use `nix develop` with `sandbox = false` for iOS builds.

---

### 4. Data Flow Comparison

| Current (Web) | iOS Target |
|---------------|------------|
| Browser sends JSON POST to localhost:8080 | Swift encodes `Codable` struct to JSON string |
| Warp receives request, Servant routes | C bridge function called directly (in-process) |
| Handler decodes JSON, calls library | FFI export decodes JSON, calls library |
| Handler encodes response JSON | FFI export encodes response JSON, returns CString |
| Warp sends HTTP response | Swift decodes JSON from CString into Codable struct |
| React updates UI state | SwiftUI @Observable state update triggers re-render |

The wire format (JSON) is **identical**. The transport changes from HTTP to in-process function call.

---

### 5. Phased Implementation Plan

#### Phase 1: Refactoring (no new platform code)
1. Extract JSON request/response types from `harmonic-function-server.hs` into `Data.HarmonicAnalysis.API.Types`
2. Extract handler logic into `Data.HarmonicAnalysis.API.Handlers` (pure functions, no `Handler` monad)
3. Rewrite `harmonic-function-server.hs` to import from shared modules
4. Verify all existing tests pass, web frontend unaffected

#### Phase 2: FFI Layer
5. Write `Data.HarmonicAnalysis.FFI` with `foreign export ccall` for core endpoints (start with `hs_analyze` only)
6. Write `bridge/harmonic_bridge.{h,c}` with RTS init/shutdown and the analyze wrapper
7. Add `foreign-library fretboard-ios` stanza to cabal file
8. Verify the foreign library builds on the **host** platform (macOS, not cross-compiled yet)

#### Phase 3: Cross-Compilation
9. Cross-compile OpenBLAS for iOS simulator (`arm64-apple-ios-simulator`)
10. Build or obtain GMP/mini-gmp for iOS simulator
11. Set up GHC cross-compiler for `aarch64-apple-ios` (Nix overlay or manual hadrian build)
12. Cross-compile `fretboard-ios` foreign library
13. Verify static library produces correct symbols: `nm libfretboard_ios.a | grep hs_analyze`

#### Phase 4: iOS App Shell
14. Create `ios-app/` directory structure, `project.yml`, `Package.swift`
15. Write `module.modulemap` and bridging configuration
16. Write minimal `HarmonicBridge.swift` — init RTS, call `hs_analyze`, print result
17. Build and run on iOS Simulator
18. Verify: app launches, RTS initializes, a hardcoded analysis request returns correct JSON

#### Phase 5: Full iOS App
19. Add remaining FFI exports and bridge functions
20. Build SwiftUI views mirroring the web frontend:
    - Analysis view (preset selection, chord progression input, results display)
    - Fretboard overlay diagram
    - Tonnetz widget
    - Voice leading display
21. Bundle `ammann-beekner-geometry.json` as app resource
22. Handle MusicXML catalog (deferred or on-demand download)

#### Phase 6: Polish & Distribution
23. Device builds (non-simulator)
24. XCFramework for both simulator and device
25. Code signing, provisioning profiles
26. Performance profiling (RTS heap, OpenBLAS memory)
27. CI integration (GitHub Actions with macOS runner)

---

### 6. Risk Register

| Risk | Impact | Likelihood | Mitigation |
|------|--------|------------|------------|
| **GHC cross-compiler for iOS unavailable/broken** | Blocks entire effort | Medium | Fallback to Option B (C backend). Prototype early in Phase 3. |
| **hmatrix / OpenBLAS linking issues on iOS** | Blocks analysis functions | Medium | OpenBLAS iOS builds are well-documented. If blocked, consider Accelerate.framework (Apple's BLAS) via a custom hmatrix backend. |
| **GHC RTS memory pressure on iOS** | Crashes, jetsam kills | Medium | Cap RTS heap (`-M128m`), use compact regions, profile with Instruments. |
| **Music21 catalog too large for bundle** | 351MB unacceptable for App Store | High | Exclude from MVP. Provide server-backed search or on-demand download. |
| **Template Haskell in cross-compilation** | TH runs code at compile time; cross-GHC can't execute target code | High | `Finger.TH` uses TH. Either: (a) pre-generate TH splices on host, (b) use `-fexternal-interpreter`, or (c) refactor `Finger.TH` to avoid TH. |
| **Thread safety: GHC RTS + GCD** | Crashes from non-bound-thread FFI calls | Medium | All Haskell calls must go through a single serial dispatch queue. Use `runInBoundThread` in FFI exports. |
| **Bitcode requirement** | App Store may require bitcode (deprecated in Xcode 14+) | Low | Xcode 14+ dropped bitcode. Target iOS 16+ which doesn't require it. |

---

### 7. Apple Accelerate Framework Alternative

If cross-compiling OpenBLAS proves too difficult, Apple's **Accelerate.framework** provides BLAS/LAPACK and is available on iOS natively. This would require:

1. A custom `hmatrix` backend that links against Accelerate instead of OpenBLAS
2. Modifying the cabal flag from `+openblas` to a new `+accelerate` flag
3. The `hmatrix` package already supports this on macOS — the `cabal.project` flag `package hmatrix; flags: -openblas` falls back to system BLAS, which on Apple platforms is Accelerate

This is likely the **path of least resistance** for BLAS on iOS and avoids cross-compiling OpenBLAS entirely.

**Recommended cabal.project addition for iOS:**
```
if os(ios)
  package hmatrix
    flags: -openblas
```

---

### 8. Directory Structure (Final)

```
fretboard-thoery/
├── packages/fretboard-thoery/
│   ├── src/
│   │   └── Data/HarmonicAnalysis/
│   │       ├── FFI.hs              ← NEW: foreign exports
│   │       ├── API/
│   │       │   ├── Types.hs        ← NEW: shared JSON types
│   │       │   └── Handlers.hs     ← NEW: shared handler logic
│   │       └── ... (existing)
│   ├── ffi/                         ← NEW: FFI module source dir
│   ├── app/
│   │   └── harmonic-function-server.hs  (refactored to use API.*)
│   └── fretboard-thoery.cabal      (+ foreign-library stanza)
├── bridge/                          ← NEW
│   ├── harmonic_bridge.h
│   └── harmonic_bridge.c
├── ios-app/                         ← NEW
│   ├── project.yml                  (XcodeGen spec)
│   ├── Package.swift                (SPM manifest)
│   ├── HarmonicAnalyzer/
│   │   ├── HarmonicAnalyzerApp.swift
│   │   ├── HarmonicBridge.swift
│   │   ├── Views/
│   │   │   ├── AnalysisView.swift
│   │   │   ├── FretboardView.swift
│   │   │   ├── TonnetzView.swift
│   │   │   └── VoiceLeadingView.swift
│   │   ├── Models/
│   │   │   ├── AnalyzeRequest.swift
│   │   │   ├── AnalyzeResponse.swift
│   │   │   └── ... (Codable types)
│   │   ├── lib/                     (populated by build script)
│   │   │   ├── module.modulemap
│   │   │   ├── harmonic_bridge.h
│   │   │   ├── libfretboard_ios.a
│   │   │   ├── libHSrts.a
│   │   │   ├── libopenblas.a (or uses Accelerate)
│   │   │   └── libgmp.a
│   │   ├── include/                 (GHC RTS headers)
│   │   └── Resources/
│   │       └── ammann-beekner-geometry.json
│   └── bridge-Bridging-Header.h
├── scripts/
│   ├── build-ios.sh                 ← NEW
│   ├── build-openblas-ios.sh        ← NEW
│   └── gen-xcodeproj.sh             ← NEW
├── web/harmonic-analyzer/           (unchanged)
├── cabal.project                    (+ iOS conditional flags)
└── flake.nix                        (+ iOS build inputs)
```

---

### 9. Open Questions

1. **GHC cross-compiler availability:** Has anyone successfully cross-compiled GHC 9.8 for `aarch64-apple-ios`? Need to validate this works before committing to Option A. If not, the C-backend fallback (Option B) needs prototyping.

2. **Accelerate vs OpenBLAS:** Should we prefer Apple's Accelerate framework? It eliminates cross-compilation of OpenBLAS and may perform better on Apple Silicon. The tradeoff is divergent BLAS backends between platforms.

3. **MusicXML catalog strategy:** The 351MB catalog is impractical for app bundle. Options:
   - Exclude MusicXML features from iOS MVP
   - Host catalog on a server, iOS app makes HTTP requests
   - Offer on-demand download in-app

4. **Template Haskell (`Finger.TH`):** Cross-compilation + TH is a known pain point. Evaluate whether `Finger.TH` can be refactored to avoid TH, or whether pre-generated splices suffice.

5. **CI/CD:** GitHub Actions macOS runners have Xcode but not necessarily GHC cross-compilers. The Nix setup may need a dedicated macOS build machine or self-hosted runner.
