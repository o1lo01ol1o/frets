# Agda, agda-categories and agda2hs toolchain, as a flake-parts module.
#
# Ported from the agda2hs template in ~/Work/multcategory-agda (extract, sync,
# smoke, proof hygiene, MCP server) and the library mirror used there and in
# ~/Work/goedel-derrida.
#
# Every tool is a runtime program that acts on a working tree: `$PRJ_ROOT`,
# else `$DEVENV_ROOT`, else `$PWD`.  The dev shell, `nix run .#<tool>` and the
# sandboxed `checks.agda-gates` therefore run the same store paths.
{ inputs, ... }:
{
  perSystem =
    {
      lib,
      pkgs,
      system,
      # The package set the cabal packages build with (set in flake.nix), so
      # generated Haskell is compiled by the project's GHC and not a second one.
      projectHaskellPackages,
      ...
    }:
    let
      # The one place the formal layer's paths are named.  All are relative to
      # the repository root.
      layout = {
        libraryName = "fretboard-thoery";
        libraryFile = "fretboard-thoery.agda-lib";
        sourceDir = "agda";
        # Imports every module; `agda-check` loads it and verifies the claim.
        checkRoot = "agda/Tonnetz/All.agda";
        # Imports every module agda2hs compiles.
        extractRoot = "agda/Tonnetz/Extract.agda";
        smokeSource = "agda/Tonnetz/Agda2HsSmoke.agda";
        smokeOutput = "Tonnetz/Agda2HsSmoke.hs";
        # Scratch extraction, never tracked.
        scratchDir = "generated/haskell";
        # Canonical extraction, tracked and compiled by cabal.
        committedDir = "packages/fretboard-thoery/gen";
        # Agda functions that are not extracted, mapped to hand-written Haskell.
        rewriteConfig = "agda/agda2hs-rewrites.yaml";
        # The hand-written Haskell those rewrites point at.
        primDir = "packages/fretboard-thoery/prim";
      };

      stdlib = pkgs.agdaPackages.standard-library;
      categories = pkgs.agdaPackages.agda-categories;
      agda2hsBase = inputs.agda2hs.packages.${system}.base-lib;

      stdlibName = "standard-library-${stdlib.version}";
      categoriesName = "agda-categories";
      agda2hsBaseName = "agda2hs-base";

      agda = pkgs.agda.withPackages (_: [
        stdlib
        categories
        agda2hsBase
      ]);
      agda2hs = inputs.agda2hs.lib.${system}.agda2hs.withPackages [ agda2hsBase ];

      inherit (projectHaskellPackages) ghc;

      # Shared prologue: find the working tree and refuse to act anywhere else.
      resolveRoot = ''
        root="''${PRJ_ROOT:-''${DEVENV_ROOT:-$PWD}}"
        if [ ! -f "$root/${layout.libraryFile}" ]; then
          echo "${layout.libraryFile} not found under $root: run from the repository root or set PRJ_ROOT" >&2
          exit 1
        fi
      '';

      mcpConfigProgram = pkgs.writeText "agda-mcp-config.jq" ''
        {
          "$schema": "https://github.com/InvariantHoldings/agda-mcp-server/raw/main/schemas/agda-mcp.schema.json",
          commandLineOptions: [
            "--library-file=\($root)/.agda/libraries",
            "--library=${layout.libraryName}",
            "--library=${stdlibName}",
            "--library=${categoriesName}",
            "--library=${agda2hsBaseName}",
            "--include-path=${layout.sourceDir}"
          ]
        }
      '';

      # Writable mirror of the Agda libraries under external/, plus the
      # .agda/ registry that points Agda at it.  The mirror is replaced only
      # when the store paths it was copied from change (or with --force), so
      # interface files Agda writes into it survive between runs.
      refreshLibs = pkgs.writeShellApplication {
        name = "agda-refresh-libs";
        runtimeInputs = [
          pkgs.coreutils
          pkgs.jq
        ];
        text = ''
          ${resolveRoot}
          force=0
          if [ "''${1:-}" = "--force" ]; then
            force=1
          fi

          mkdir -p "$root/external" "$root/.agda"

          # Serialize the destructive part and recover a lock left behind by
          # an interrupted run.
          lock="$root/.agda/refresh.lock"
          while ! mkdir "$lock" 2>/dev/null; do
            if [ -r "$lock/pid" ]; then
              owner="$(cat "$lock/pid")"
              if ! kill -0 "$owner" 2>/dev/null; then
                rm -rf "$lock"
                continue
              fi
            fi
            sleep 0.1
          done
          echo "$$" > "$lock/pid"
          release_lock() { rm -rf "$lock"; }
          trap release_lock EXIT INT TERM

          want="${stdlib}:${categories}:${agda2hsBase}"
          stamp="$root/external/.source-paths"
          fresh=1
          if [ "$force" -eq 1 ]; then
            fresh=0
          fi
          if [ ! -f "$stamp" ] || [ "$(cat "$stamp")" != "$want" ]; then
            fresh=0
          fi
          for library in standard-library agda-categories agda2hs-base; do
            if [ ! -d "$root/external/$library" ]; then
              fresh=0
            fi
          done

          if [ "$fresh" -eq 0 ]; then
            # Store copies are read-only; an interrupted earlier refresh may
            # have left them that way.
            chmod -R u+w "$root/external" 2>/dev/null || true
            rm -rf \
              "$root/external/standard-library" \
              "$root/external/agda-categories" \
              "$root/external/agda2hs-base" \
              "$stamp"

            cp -R "${stdlib}" "$root/external/standard-library"
            cp -R "${categories}" "$root/external/agda-categories"
            cp -R "${agda2hsBase}" "$root/external/agda2hs-base"
            chmod -R u+w "$root/external"

            # Name the libraries here rather than trusting what each nixpkgs
            # revision ships, so `depend:` lines resolve the same way everywhere.
            printf '%s\n' \
              "name: ${stdlibName}" \
              "include: src" \
              "flags:" \
              "  --warning=noUnsupportedIndexedMatch" \
              > "$root/external/standard-library/standard-library.agda-lib"
            printf '%s\n' \
              "name: ${categoriesName}" \
              "depend: ${stdlibName}" \
              "include: src/" \
              > "$root/external/agda-categories/agda-categories.agda-lib"

            printf '%s\n' "$want" > "$stamp"
          fi

          # These hold absolute paths, so they are rewritten on every run: a
          # moved checkout must not keep pointing at its old location.
          printf '%s\n' \
            "$root/external/standard-library/standard-library.agda-lib" \
            "$root/external/agda-categories/agda-categories.agda-lib" \
            "$root/external/agda2hs-base/${agda2hsBase.libraryFile}" \
            "$root/${layout.libraryFile}" \
            > "$root/.agda/libraries"
          printf '%s\n' \
            "${layout.libraryName}" \
            "${stdlibName}" \
            "${categoriesName}" \
            "${agda2hsBaseName}" \
            > "$root/.agda/defaults"
          jq -n --arg root "$root" -f ${mcpConfigProgram} > "$root/.agda-mcp.json"
        '';
      };

      # Refuses unfinished or unchecked proof text anywhere in the formal layer.
      proofHygiene = pkgs.writeShellApplication {
        name = "proof-hygiene-check";
        runtimeInputs = [ pkgs.ripgrep ];
        text = ''
          ${resolveRoot}
          cd "$root"
          if rg -n 'postulate|\{!!|\?0|(^|[[:space:]=({,;|:])\?[[:alnum:]_]*($|[[:space:])},;])|TERMINATING|NON_TERMINATING' ${layout.sourceDir}; then
            echo "proof hygiene check failed: the lines above hold a hole or an unchecked assumption" >&2
            exit 1
          fi
        '';
      };

      agdaCheck = pkgs.writeShellApplication {
        name = "agda-check";
        runtimeInputs = [
          agda
          refreshLibs
          proofHygiene
          pkgs.coreutils
          pkgs.findutils
          pkgs.gnugrep
        ];
        text = ''
          ${resolveRoot}
          export PRJ_ROOT="$root"
          export AGDA_DIR="$root/.agda"

          agda-refresh-libs
          proof-hygiene-check

          # A module the check root does not import is a module nobody
          # checked.  Make "All imports everything" a tested fact.
          check_root="$root/${layout.checkRoot}"
          unimported=0
          while IFS= read -r file; do
            if [ "$file" = "$check_root" ]; then
              continue
            fi
            relative="''${file#"$root/${layout.sourceDir}/"}"
            module="''${relative%.agda}"
            module="''${module//\//.}"
            if ! grep -qxF "import $module" "$check_root"; then
              echo "$module is not imported by ${layout.checkRoot}" >&2
              unimported=1
            fi
          done < <(find "$root/${layout.sourceDir}" -type f -name '*.agda' | LC_ALL=C sort)
          if [ "$unimported" -ne 0 ]; then
            exit 1
          fi

          cd "$root"
          agda --library-file="$root/.agda/libraries" "$check_root"
        '';
      };

      # Extracts into the scratch tree.  A run is a complete snapshot, never an
      # overlay, so stale modules cannot survive and the result can be compared
      # with the committed tree.
      agda2hsExtract = pkgs.writeShellApplication {
        name = "agda2hs-extract";
        runtimeInputs = [
          agda2hs
          refreshLibs
          pkgs.coreutils
          pkgs.findutils
          pkgs.ormolu
        ];
        text = ''
          ${resolveRoot}
          export PRJ_ROOT="$root"
          export AGDA_DIR="$root/.agda"
          out="''${AGDA2HS_OUT:-$root/${layout.scratchDir}}"

          agda-refresh-libs
          rm -rf "$out"
          mkdir -p "$out"

          sources=("$@")
          if [ "''${#sources[@]}" -eq 0 ]; then
            sources=("$root/${layout.extractRoot}")
          fi

          for source in "''${sources[@]}"; do
            if [ ! -f "$source" ] && [ -f "$root/$source" ]; then
              source="$root/$source"
            fi
            if [ ! -f "$source" ]; then
              echo "agda2hs source not found: $source" >&2
              exit 1
            fi
            agda2hs --erasure \
              --config "$root/${layout.rewriteConfig}" \
              -l ${agda2hsBaseName} \
              -i "$root/${layout.sourceDir}" \
              "$source" \
              -o "$out"
          done

          find "$out" -type f -name '*.hs' -exec ormolu --mode inplace {} +
        '';
      };

      # Replacing the committed extraction is explicit.  Extraction and every
      # gate leave it untouched, so drift is compared before it is overwritten.
      agda2hsSync = pkgs.writeShellApplication {
        name = "agda2hs-sync";
        runtimeInputs = [
          agda2hsExtract
          pkgs.coreutils
        ];
        text = ''
          ${resolveRoot}
          export PRJ_ROOT="$root"
          AGDA2HS_OUT="$root/${layout.scratchDir}" agda2hs-extract
          rm -rf "$root/${layout.committedDir}"
          mkdir -p "$root/${layout.committedDir}"
          cp -R "$root/${layout.scratchDir}/." "$root/${layout.committedDir}/"
        '';
      };

      agda2hsDriftCheck = pkgs.writeShellApplication {
        name = "agda2hs-drift-check";
        runtimeInputs = [
          agda2hsExtract
          pkgs.diffutils
        ];
        text = ''
          ${resolveRoot}
          export PRJ_ROOT="$root"
          AGDA2HS_OUT="$root/${layout.scratchDir}" agda2hs-extract
          if ! diff -ru "$root/${layout.committedDir}" "$root/${layout.scratchDir}"; then
            echo "${layout.committedDir} does not match what the Agda sources extract to: run agda2hs-sync" >&2
            exit 1
          fi
          echo "${layout.committedDir} matches the Agda sources"
        '';
      };

      agda2hsSmoke = pkgs.writeShellApplication {
        name = "agda2hs-smoke";
        runtimeInputs = [
          agda2hsExtract
          ghc
        ];
        text = ''
          ${resolveRoot}
          export PRJ_ROOT="$root"
          AGDA2HS_OUT="$root/${layout.scratchDir}" \
            agda2hs-extract "$root/${layout.smokeSource}"
          ghc -fno-code -Wall -Werror \
            -i"$root/${layout.scratchDir}" \
            -i"$root/${layout.primDir}" \
            "$root/${layout.scratchDir}/${layout.smokeOutput}"
        '';
      };

      agdaMcpServer = pkgs.callPackage ./agda-mcp-server.nix { src = inputs.agda-mcp-server; };

      # The MCP server bound to this project's libraries.  Standard output is
      # the JSON-RPC channel, so the library refresh reports on standard error.
      projectAgdaMcpServer = pkgs.writeShellApplication {
        name = "fretboard-agda-mcp-server";
        runtimeInputs = [
          agdaMcpServer
          refreshLibs
        ];
        text = ''
          if [ -n "''${AGDA_MCP_ROOT:-}" ]; then
            export PRJ_ROOT="$AGDA_MCP_ROOT"
          fi
          ${resolveRoot}
          export PRJ_ROOT="$root"
          agda-refresh-libs >&2
          export AGDA_DIR="$root/.agda"
          export AGDA_BIN="${agda}/bin/agda"
          export AGDA_MCP_ROOT="$root"
          exec agda-mcp-server "$@"
        '';
      };

      tools = {
        agda-refresh-libs = refreshLibs;
        proof-hygiene-check = proofHygiene;
        agda-check = agdaCheck;
        agda2hs-extract = agda2hsExtract;
        agda2hs-sync = agda2hsSync;
        agda2hs-drift-check = agda2hsDriftCheck;
        agda2hs-smoke = agda2hsSmoke;
        agda-mcp-server = agdaMcpServer;
        fretboard-agda-mcp-server = projectAgdaMcpServer;
      };

      # Exactly what the gates read, so unrelated edits do not rebuild them.
      gateSource = lib.fileset.toSource {
        root = ../.;
        fileset = lib.fileset.unions [
          ../agda
          ../fretboard-thoery.agda-lib
          ../packages/fretboard-thoery/gen
          ../packages/fretboard-thoery/prim
        ];
      };
    in
    {
      packages = tools;

      apps = lib.mapAttrs (_: tool: {
        type = "app";
        program = lib.getExe tool;
      }) tools;

      checks = {
        # Typechecks the formal layer, then proves the committed Haskell is
        # what it extracts to and that the project's GHC accepts it.
        agda-gates =
          pkgs.runCommand "fretboard-agda-gates"
            {
              nativeBuildInputs = [
                agdaCheck
                agda2hsDriftCheck
                agda2hsSmoke
                ghc
                pkgs.findutils
              ];
            }
            ''
              cp -R ${gateSource} work
              chmod -R u+w work
              cd work
              export HOME="$TMPDIR/home"
              mkdir -p "$HOME"
              export PRJ_ROOT="$PWD"

              agda-check
              agda2hs-drift-check
              find ${layout.committedDir} -type f -name '*.hs' -print0 \
                | xargs -0 ghc -fno-code -i${layout.committedDir} -i${layout.primDir}
              agda2hs-smoke

              touch "$out"
            '';

        # Forces every tool to build, which runs shellcheck on each script.
        agda-tooling = pkgs.linkFarmFromDrvs "fretboard-agda-tooling" (lib.attrValues tools);
      };

      devenv.shells.default = {
        packages = [
          agda
          agda2hs
          pkgs.ormolu
        ]
        ++ lib.attrValues tools;

        enterShell = ''
          export AGDA_DIR="$DEVENV_ROOT/.agda"
          if ! PRJ_ROOT="$DEVENV_ROOT" agda-refresh-libs; then
            echo "agda-refresh-libs failed: Agda will not find its libraries until it succeeds" >&2
          fi
        '';
      };
    };
}
