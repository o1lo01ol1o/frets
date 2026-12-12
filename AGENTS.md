# Repository Guidelines

## Domain Philosophy
Treat the Haskell codebase as the single source of truth for musical algebra: model pitch classes, transformations, and fretboard behaviors as composable types, then expose them through backend endpoints. The JavaScript frontend should compose REST calls to those services instead of re-implementing musical logic in TypeScript.  IT IS IMPERATIVE THAT ALL IMPLEMENTATIONS BE ALGEBRAIC AND RESPECT THE SSOT PRINCIPLE.

## Project Structure & Module Organization
Core Haskell logic lives in `packages/fretboard-thoery/src`, with harmonic analysis under `Data/HarmonicAnalysis/*`, fretboard models in `Fretboard/*`, and server entry points in `app/`. Tests and benchmarks sit in `packages/fretboard-thoery/test` and `packages/fretboard-thoery/bench`. The diagram package mirrors that layout in `packages/fretboard-diagram/{src,app,test}`. The React UI is under `web/harmonic-analyzer/src`, serving assets from `public/`.

## Formal Layer (Agda)
Categorical foundations live in `agda/`, checked against `standard-library`, `agda-categories` and
`agda2hs-base`. The toolchain is defined in `nix/agda.nix`; each tool is in the dev shell and is
also runnable as `nix run .#<tool>` from the repository root.

- `agda-check` typechecks `agda/Tonnetz/All.agda`. It fails on holes, postulates and termination
  pragmas, and on any module under `agda/` that `All` does not import.
- `agda/Tonnetz/Extract.agda` imports the modules agda2hs compiles. Extracted modules may depend
  only on `agda2hs-base`; proofs about them go in separate modules that may also import
  `agda-categories`.
- `agda2hs-sync` regenerates `packages/fretboard-thoery/gen`, which is tracked and built by cabal.
  Never edit `gen` by hand. `agda2hs-drift-check` fails when `gen` no longer matches the Agda
  sources, and `nix build .#checks.<system>.agda-gates` runs the typecheck, the drift check and a
  GHC compile of `gen` in the sandbox.
- agda2hs cannot extract recursion on the constructors of numbers, and `agda2hs-base` has no
  integer division. A function that needs either is defined in Agda under `agda/Tonnetz/Prim/`
  for the proofs, mapped in `agda/agda2hs-rewrites.yaml` to a hand-written twin under
  `packages/fretboard-thoery/prim/`, and tied to it by a contract: Agda proves the contract of
  its definition and a Haskell test checks the same contract of the twin. Keep `prim` as small as
  possible and never add an entry without both halves of its contract.
- `agda-refresh-libs` writes a readable copy of the libraries to `external/` (untracked); read
  `external/agda-categories/src` to find existing constructions before defining new ones.
- Nix only sees tracked files, so `git add` a new file under `agda/`, `nix/` or `gen` before
  running the sandboxed check.
- The construction being formalised follows the papers under `references/`; each has a `NOTES.md`
  that separates what the paper defines from what this project adds. Read those notes before
  changing a core definition.

## Coding Style & Naming Conventions
Match the existing two-space indentation and align multi-line type signatures and records as seen in `packages/fretboard-thoery/src`. Keep module names in PascalCase, functions and values in `camelCase`, and export lists explicit. Include type signatures for every exported binding. Run `cabal-fmt` on `.cabal` files and `nixfmt` on Nix sources before committing. React components belong in `PascalCase.tsx`, shared helpers in `camelCase.ts`, and JSX should stay within 100 columns to mirror current formatting.

## Testing Guidelines
The test harness uses Tasty with HUnit plus Hedgehog/QuickCheck helpers (`packages/fretboard-thoery/test/Spec`). Add property tests alongside unit assertions when touching harmonic search or matrix math, and rely on `WindowedDebug.hs` for deterministically reproducing tricky paths. Always execute `cabal test ... --test-show-details=always` prior to review. Frontend updates must pass `bun run typecheck` and compile cleanly with `bun run build`; add vitest stories if you introduce complex UI logic.

## Commit & Pull Request Guidelines
Write imperative, descriptive commits (e.g. `Refine Neo-Riemannian tension weighting`) and wrap bodies at 72 columns when extra context is needed. Squash noisy WIP commits before opening a PR. Pull requests should summarize the musical or UX impact, link related issues, and attach screenshots or benchmark output for visual or performance changes. Confirm all relevant build, test, and bench commands locally, and note follow-up work explicitly if scope remains limited.
