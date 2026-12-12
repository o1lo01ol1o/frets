{
  description = "Fretboard Theory development environment";

  inputs = {
    devenv-root = {
      url = "file+file:///dev/null";
      flake = false;
    };
    flake-parts.url = "github:hercules-ci/flake-parts";
    nixpkgs.url = "github:cachix/devenv-nixpkgs/rolling";
    devenv.url = "github:cachix/devenv";
    devenv.inputs.nixpkgs.follows = "nixpkgs";
    mcp-hls = {
      url = "github:o1lo01ol1o/mcp-haskell";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Agda toolchain; see nix/agda.nix.
    agda2hs = {
      url = "github:agda/agda2hs";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    agda-mcp-server = {
      url = "github:lionofjewdah/agda-mcp-server";
      flake = false;
    };
  };

  outputs =
    inputs@{
      flake-parts,
      devenv-root,
      mcp-hls,
      ...
    }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      imports = [
        inputs.devenv.flakeModule
        ./nix/agda.nix
      ];
      systems = [
        "x86_64-linux"
        "i686-linux"
        "x86_64-darwin"
        "aarch64-linux"
        "aarch64-darwin"
      ];

      perSystem =
        {
          config,
          pkgs,
          system,
          ...
        }:
        let
          ghcVersion = "ghc98";
          haskellPackages = pkgs.haskell.packages.${ghcVersion};
          ghcWithHMatrix = haskellPackages.ghcWithPackages (ps: with ps; [ hmatrix ]);

          mcpPackages = inputs."mcp-hls".packages;
          mcpGhcid =
            if builtins.hasAttr system mcpPackages then
              let
                perSystemPackages = mcpPackages.${system};
              in
              if builtins.hasAttr "mcp-ghcid" perSystemPackages then
                perSystemPackages."mcp-ghcid"
              else
                throw "mcp-ghcid package not available for system ${system}"
            else
              throw "mcp-haskell flake does not expose packages for system ${system}";

          fretboardThoeryDrv =
            haskellPackages.callCabal2nix "fretboard-thoery" ./packages/fretboard-thoery
              { };
          fretboardDiagramDrv =
            haskellPackages.callCabal2nix "fretboard-diagram" ./packages/fretboard-diagram
              { };
          devenvRootPath = inputs."devenv-root".outPath;
          devenvRootContent =
            if builtins.pathExists devenvRootPath then builtins.readFile devenvRootPath else "";
          devenvRootFallback =
            let
              fromEnv = builtins.getEnv "DEVENV_ROOT";
              fromPwd = builtins.getEnv "PWD";
            in
            if fromEnv != "" then fromEnv else fromPwd;

          devenvShell = {
            devenv.root = if devenvRootContent != "" then devenvRootContent else devenvRootFallback;

            packages = [
              pkgs.git
              mcpGhcid
              pkgs.openblasCompat
              pkgs.cabal-install
              pkgs.haskellPackages.cabal-fmt
              pkgs.llvmPackages_18.clang
              pkgs.llvm_18
              pkgs.nixfmt
            ]
            ++ pkgs.lib.optionals pkgs.stdenv.isDarwin [
              pkgs.xcodegen
            ];

            stdenv = pkgs.llvmPackages_18.stdenv;

            languages.nix.enable = true;
            languages.typescript.enable = true;
            languages.javascript = {
              enable = true;
              bun = {
                enable = true;
                install.enable = true;
              };
            };

            languages.haskell = {
              enable = true;
              package = ghcWithHMatrix;
            };

            languages.python = {
              enable = true;
              package = pkgs.python310;
              uv.enable = true;
            };

            difftastic.enable = true;

            scripts.full-stack.exec = ''
              set -euo pipefail
              : ''${DEVENV_ROOT:="$(pwd)"}
              cd "''${DEVENV_ROOT}"
              export PORT="''${PORT:-8081}"
              cabal run exe:harmonic-function-server &
              SERVER_PID=$!
              (
                cd web/harmonic-analyzer
                if [ ! -d node_modules ]; then
                  bun install
                fi
                bun run dev
              ) &
              FRONT_PID=$!
              trap 'kill $SERVER_PID $FRONT_PID 2>/dev/null' EXIT
              wait -n $SERVER_PID $FRONT_PID
            '';

            scripts.ios-stage-sim-libs.exec = ''
                            set -euo pipefail
                            : ''${DEVENV_ROOT:="$(pwd)"}
                            cd "''${DEVENV_ROOT}"

                            if [ "$(uname -s)" != "Darwin" ]; then
                              echo "ios-stage-sim-libs is only supported on macOS." >&2
                              exit 1
                            fi

                            IOS_STAGE_MODE="''${IOS_STAGE_MODE:-host}"

                            build_cross_out() {
                              local attr_path="$1"

                              nix build --impure --print-out-paths --no-link --expr "
                                let
                                  pkgs = import <nixpkgs> {
                                    system = builtins.currentSystem;
                                    config = {
                                      allowUnfree = true;
                                      allowBroken = true;
                                    };
                                    crossSystem = {
                                      config = \"aarch64-apple-ios\";
                                      darwinPlatform = \"ios-simulator\";
                                      useiOSPrebuilt = true;
                                      sdkVer = \"14.3\";
                                      xcodeVer = \"12.3\";
                                      xcodePlatform = \"iPhoneSimulator\";
                                    };
                                  };
                                in pkgs.''${attr_path}
                              " | tail -n1
                            }

                            copy_named_lib() {
                              local source_root="$1"
                              local target_name="$2"
                              local source_path
                              source_path="$(
                                find "$source_root" -type f \( -name "$target_name" -o -name "''${target_name%.a}-"'*.a' \) \
                                  | head -n1
                              )"

                              if [ -z "$source_path" ]; then
                                echo "Unable to locate $target_name in $source_root" >&2
                                exit 1
                              fi

                              cp "$source_path" "ios-app/HarmonicAnalyzer/lib/$target_name"
                            }

                            stage_optional_file() {
                              local source_path="$1"
                              local target_path="$2"

                                            if [ -f "$source_path" ]; then
                                              mkdir -p "$(dirname "$target_path")"
                                              cp "$source_path" "$target_path"
                                              return 0
                                            fi

                                            return 1
                                          }

                                          stage_named_path() {
                                            local source_path="$1"
                                            local target_name="$2"

                                            if [ -n "$source_path" ]; then
                                              if [ ! -f "$source_path" ]; then
                                                echo "Configured path for $target_name does not exist: $source_path" >&2
                                                exit 1
                                              fi

                                              cp "$source_path" "ios-app/HarmonicAnalyzer/lib/$target_name"
                                              echo "Staged $target_name from $source_path"
                                            fi
                                          }

                                          have_runtime_inputs() {
                                            [ -f ios-app/HarmonicAnalyzer/lib/libHSrts.a ] \
                                              && [ -f ios-app/HarmonicAnalyzer/lib/libopenblas.a ] \
                                              && [ -f ios-app/HarmonicAnalyzer/lib/libgmp.a ] \
                                              && [ -f ios-app/HarmonicAnalyzer/lib/libffi.a ] \
                                              && [ -f ios-app/HarmonicAnalyzer/include/rts/HsFFI.h ]
                                          }

                                          mkdir -p ios-app/HarmonicAnalyzer/lib ios-app/HarmonicAnalyzer/include/rts

                                          FRETBOARD_LIB_PATH="''${IOS_FRETBOARD_LIB_PATH:-}"
                                          if [ -z "$FRETBOARD_LIB_PATH" ]; then
                                            for candidate in \
                                              build/ios-simulator/libfretboard_ios.a \
                                              build/ios/libfretboard_ios.a \
                                              packages/fretboard-thoery/dist-newstyle/build/*/*/fretboard-thoery-*/f/fretboard-ios/build/libfretboard_ios.a \
                                              packages/fretboard-thoery/dist-newstyle/build/*/*/fretboard-thoery-*/build/libfretboard_ios.a
                                            do
                                              for resolved in $candidate; do
                                                if [ -f "$resolved" ]; then
                                                  FRETBOARD_LIB_PATH="$resolved"
                                                  break 2
                                                fi
                                              done
                                            done
                                          fi

                                          if [ -n "$FRETBOARD_LIB_PATH" ] && [ -f "$FRETBOARD_LIB_PATH" ]; then
                                            cp "$FRETBOARD_LIB_PATH" ios-app/HarmonicAnalyzer/lib/libfretboard_ios.a
                                            echo "Staged libfretboard_ios.a from $FRETBOARD_LIB_PATH"
                                          elif [ -f ios-app/HarmonicAnalyzer/lib/libfretboard_ios.a ]; then
                                            echo "Using existing staged libfretboard_ios.a"
                                          else
                                            printf '%s\n' \
                                              'libfretboard_ios.a is not available yet.' \
                                              "" \
                                              'Stage it by setting IOS_FRETBOARD_LIB_PATH to a cross-built archive, or copy it to:' \
                                              '  ios-app/HarmonicAnalyzer/lib/libfretboard_ios.a'
                                          fi

                                          MUSIC21_CATALOG_PATH="''${IOS_MUSIC21_CATALOG_PATH:-}"
                                          if [ -z "$MUSIC21_CATALOG_PATH" ] && [ -f build/music21_corpus_catalog.json ]; then
                                            MUSIC21_CATALOG_PATH="build/music21_corpus_catalog.json"
                                          fi

                                          if [ -n "$MUSIC21_CATALOG_PATH" ]; then
                                            if stage_optional_file \
                                              "$MUSIC21_CATALOG_PATH" \
                                              "ios-app/HarmonicAnalyzer/Resources/music21_corpus_catalog.json"; then
                                              echo "Staged music21 catalog from $MUSIC21_CATALOG_PATH"
                                            else
                                              echo "IOS_MUSIC21_CATALOG_PATH does not exist: $MUSIC21_CATALOG_PATH" >&2
                                              exit 1
                                            fi
                                          fi

                                          stage_named_path "''${IOS_HSRTS_LIB_PATH:-}" "libHSrts.a"
                                          stage_named_path "''${IOS_OPENBLAS_LIB_PATH:-}" "libopenblas.a"
                                          stage_named_path "''${IOS_GMP_LIB_PATH:-}" "libgmp.a"
                                          stage_named_path "''${IOS_LIBFFI_LIB_PATH:-}" "libffi.a"

                                          GHC_INCLUDE_PATH="''${IOS_GHC_INCLUDE_PATH:-}"
                                          if [ -n "$GHC_INCLUDE_PATH" ]; then
                                            if [ ! -d "$GHC_INCLUDE_PATH" ]; then
                                              echo "Configured GHC include path does not exist: $GHC_INCLUDE_PATH" >&2
                                              exit 1
                                            fi

                                            cp -R "$GHC_INCLUDE_PATH/." ios-app/HarmonicAnalyzer/include/rts/
                                            echo "Staged GHC RTS headers from $GHC_INCLUDE_PATH"
                                          fi

                            if have_runtime_inputs; then
                              echo "Using host-staged iOS runtime archives and RTS headers"
                              exit 0
                            fi

                            if [ "$IOS_STAGE_MODE" = "nix-cross" ]; then
                              echo "IOS_STAGE_MODE=nix-cross: staging RTS/dependency archives via nix cross toolchain"
                              GHC_OUT="$(build_cross_out haskell.packages.ghc96.ghc)"
                              OPENBLAS_OUT="$(build_cross_out openblas)"
                              GMP_OUT="$(build_cross_out gmp)"
                              LIBFFI_OUT="$(build_cross_out libffi)"

                              copy_named_lib "$GHC_OUT" "libHSrts.a"
                              copy_named_lib "$OPENBLAS_OUT" "libopenblas.a"
                              copy_named_lib "$GMP_OUT" "libgmp.a"
                              copy_named_lib "$LIBFFI_OUT" "libffi.a"

                              GHC_INCLUDE_DIR="$(
                                find "$GHC_OUT" -type d -path '*lib/ghc-*/include' | head -n1
                              )"

                              if [ -z "$GHC_INCLUDE_DIR" ]; then
                                echo "Unable to locate GHC RTS headers in $GHC_OUT" >&2
                                exit 1
                              fi

                              cp -R "$GHC_INCLUDE_DIR/." ios-app/HarmonicAnalyzer/include/rts/
                              echo "Staged RTS/dependency archives via nix cross toolchain"
                              exit 0
                            fi

                            if [ "$IOS_STAGE_MODE" != "host" ]; then
                              echo "Unsupported IOS_STAGE_MODE: $IOS_STAGE_MODE" >&2
                              echo "Expected one of: host, nix-cross" >&2
                              exit 1
                            fi

              printf '%s\n' \
                'Host-Xcode mode is active, so ios-stage-sim-libs will not attempt a nixpkgs' \
                'cross-GHC build for the Haskell runtime archives unless you opt in with:' \
                '  IOS_STAGE_MODE=nix-cross' \
                "" \
                'Provide the missing runtime inputs explicitly:' \
                '  IOS_HSRTS_LIB_PATH' \
                '  IOS_OPENBLAS_LIB_PATH' \
                '  IOS_GMP_LIB_PATH' \
                '  IOS_LIBFFI_LIB_PATH' \
                '  IOS_GHC_INCLUDE_PATH' \
                "" \
                'Or stage these files directly under:' \
                '  ios-app/HarmonicAnalyzer/lib' \
                '  ios-app/HarmonicAnalyzer/include/rts' \
                >&2
              exit 1
            '';

            scripts.ios-test.exec = ''
              set -euo pipefail
              : ''${DEVENV_ROOT:="$(pwd)"}
              cd "''${DEVENV_ROOT}"

              XCODE_DEVELOPER_DIR="''${IOS_XCODE_DEVELOPER_DIR:-/Applications/Xcode.app/Contents/Developer}"
              if [ ! -x "$XCODE_DEVELOPER_DIR/usr/bin/xcodebuild" ]; then
                XCODE_DEVELOPER_DIR="$(/usr/bin/xcode-select -p 2>/dev/null || true)"
              fi

              if [ ! -x "$XCODE_DEVELOPER_DIR/usr/bin/xcodebuild" ]; then
                echo "Unable to locate a usable host Xcode developer directory." >&2
                exit 1
              fi

              run_apple_tool() {
                env \
                  -u AR \
                  -u AS \
                  -u CC \
                  -u CXX \
                  -u CPP \
                  -u CFLAGS \
                  -u CXXFLAGS \
                  -u LDFLAGS \
                  -u LD \
                  -u LDPLUSPLUS \
                  -u NM \
                  -u RANLIB \
                  -u SDKROOT \
                  -u MACOSX_DEPLOYMENT_TARGET \
                  -u IPHONEOS_DEPLOYMENT_TARGET \
                  -u STRIP \
                  DEVELOPER_DIR="$XCODE_DEVELOPER_DIR" \
                  "$@"
              }

              if [ "$(uname -s)" != "Darwin" ]; then
                echo "ios-test is only supported on macOS." >&2
                exit 1
              fi

              DESTINATION="''${IOS_SIMULATOR_DESTINATION:-platform=iOS Simulator,name=iPhone 15}"
              DERIVED_DATA="''${IOS_DERIVED_DATA_PATH:-/tmp/harmonic-analyzer-derived}"
              ONLY_TESTING="''${IOS_ONLY_TESTING:-}"
              LIB_DIR="ios-app/HarmonicAnalyzer/lib"

              ./scripts/build-ios.sh --simulator
              ios-stage-sim-libs

              for required_lib in libfretboard_ios.a libHSrts.a libopenblas.a libgmp.a libffi.a; do
                if [ ! -f "$LIB_DIR/$required_lib" ]; then
                  echo "Missing staged iOS archive: $LIB_DIR/$required_lib" >&2
                  echo "Build or copy the required simulator static libraries before running ios-test." >&2
                  exit 1
                fi
              done

              run_apple_tool xcodebuild \
                -project ios-app/HarmonicAnalyzer.xcodeproj \
                -scheme HarmonicAnalyzer \
                -destination "$DESTINATION" \
                -derivedDataPath "$DERIVED_DATA" \
                CODE_SIGNING_ALLOWED=NO \
                build-for-testing

              if [ -n "$ONLY_TESTING" ]; then
                run_apple_tool xcodebuild \
                  -project ios-app/HarmonicAnalyzer.xcodeproj \
                  -scheme HarmonicAnalyzer \
                  -destination "$DESTINATION" \
                  -derivedDataPath "$DERIVED_DATA" \
                  CODE_SIGNING_ALLOWED=NO \
                  -only-testing:"$ONLY_TESTING" \
                  test-without-building
              else
                run_apple_tool xcodebuild \
                  -project ios-app/HarmonicAnalyzer.xcodeproj \
                  -scheme HarmonicAnalyzer \
                  -destination "$DESTINATION" \
                  -derivedDataPath "$DERIVED_DATA" \
                  CODE_SIGNING_ALLOWED=NO \
                  test-without-building
              fi
            '';

            scripts.ios-sim.exec = ''
              set -euo pipefail
              : ''${DEVENV_ROOT:="$(pwd)"}
              cd "''${DEVENV_ROOT}"

              XCODE_DEVELOPER_DIR="''${IOS_XCODE_DEVELOPER_DIR:-/Applications/Xcode.app/Contents/Developer}"
              if [ ! -x "$XCODE_DEVELOPER_DIR/usr/bin/xcodebuild" ]; then
                XCODE_DEVELOPER_DIR="$(/usr/bin/xcode-select -p 2>/dev/null || true)"
              fi

              if [ ! -x "$XCODE_DEVELOPER_DIR/usr/bin/xcodebuild" ]; then
                echo "Unable to locate a usable host Xcode developer directory." >&2
                exit 1
              fi

              run_apple_tool() {
                env \
                  -u AR \
                  -u AS \
                  -u CC \
                  -u CXX \
                  -u CPP \
                  -u CFLAGS \
                  -u CXXFLAGS \
                  -u LDFLAGS \
                  -u LD \
                  -u LDPLUSPLUS \
                  -u NM \
                  -u RANLIB \
                  -u SDKROOT \
                  -u MACOSX_DEPLOYMENT_TARGET \
                  -u IPHONEOS_DEPLOYMENT_TARGET \
                  -u STRIP \
                  DEVELOPER_DIR="$XCODE_DEVELOPER_DIR" \
                  "$@"
              }

              if [ "$(uname -s)" != "Darwin" ]; then
                echo "ios-sim is only supported on macOS." >&2
                exit 1
              fi

              SIMULATOR_NAME="''${IOS_SIMULATOR_NAME:-iPhone 15}"
              DESTINATION="''${IOS_SIMULATOR_DESTINATION:-platform=iOS Simulator,name=$SIMULATOR_NAME}"
              DERIVED_DATA="''${IOS_DERIVED_DATA_PATH:-/tmp/harmonic-analyzer-derived}"
              APP_PATH="$DERIVED_DATA/Build/Products/Debug-iphonesimulator/HarmonicAnalyzer.app"
              BUNDLE_ID="com.arity.harmonic-analyzer"
              LIB_DIR="ios-app/HarmonicAnalyzer/lib"

              ./scripts/build-ios.sh --simulator
              ios-stage-sim-libs

              for required_lib in libfretboard_ios.a libHSrts.a libopenblas.a libgmp.a libffi.a; do
                if [ ! -f "$LIB_DIR/$required_lib" ]; then
                  echo "Missing staged iOS archive: $LIB_DIR/$required_lib" >&2
                  echo "Build or copy the required simulator static libraries before running ios-sim." >&2
                  exit 1
                fi
              done

              run_apple_tool xcodebuild \
                -project ios-app/HarmonicAnalyzer.xcodeproj \
                -scheme HarmonicAnalyzer \
                -destination "$DESTINATION" \
                -derivedDataPath "$DERIVED_DATA" \
                CODE_SIGNING_ALLOWED=NO \
                build

              DEVICE_ID="$(
                run_apple_tool xcrun simctl list devices available \
                  | awk -v name="$SIMULATOR_NAME" '
                      index($0, name " (") {
                        if (match($0, /\(([0-9A-F-]{36})\)/)) {
                          print substr($0, RSTART + 1, RLENGTH - 2)
                          exit
                        }
                      }
                    '
              )"

              if [ -z "$DEVICE_ID" ]; then
                echo "Unable to find an available simulator named \"$SIMULATOR_NAME\"." >&2
                exit 1
              fi

              open -a Simulator >/dev/null 2>&1 || true
              run_apple_tool xcrun simctl boot "$DEVICE_ID" >/dev/null 2>&1 || true
              run_apple_tool xcrun simctl bootstatus "$DEVICE_ID" -b

              if [ ! -d "$APP_PATH" ]; then
                echo "Built app not found at $APP_PATH" >&2
                exit 1
              fi

              run_apple_tool xcrun simctl install "$DEVICE_ID" "$APP_PATH"
              run_apple_tool xcrun simctl launch "$DEVICE_ID" "$BUNDLE_ID"
            '';
          };
        in
        {
          _module.args.pkgs = import inputs.nixpkgs {
            inherit system;
            config = {
              allowUnfree = true;
              allowBroken = true;
            };
          };
          # nix/agda.nix compiles extracted Haskell with this package set.
          _module.args.projectHaskellPackages = haskellPackages;

          packages = {
            default = fretboardThoeryDrv;
            "fretboard-thoery" = fretboardThoeryDrv;
            "fretboard-diagram" = fretboardDiagramDrv;
            "mcp-ghcid" = mcpGhcid;
          };

          devenv.shells.default = devenvShell;

          apps = {
            "mcp-ghcid" = {
              type = "app";
              program = "${mcpGhcid}/bin/mcp-ghcid";
            };
          };
        };

      flake = { };
    };
}
