#!/usr/bin/env bash
set -euo pipefail

mode="${1:-all}"
case "${mode}" in
  all|rhythm|harmony|modulation|structural|learnable|ten-chord-bo|fixed-cardinality-random|joint|bach-cem|bach-generations|bach-v8-zero-rest) ;;
  *) printf 'usage: %s [all|rhythm|harmony|modulation|structural|learnable|ten-chord-bo|fixed-cardinality-random|joint|bach-cem|bach-generations|bach-v8-zero-rest]\n' "$0" >&2; exit 2 ;;
esac

script_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
web_root="$(cd "${script_dir}/.." && pwd)"
mazzola_root="${MAZZOLA_MODULATION_ROOT:-$(cd "${web_root}/../../.." && pwd)/mazzola-modulation}"
cabal_command="${CABAL:-cabal}"

build_targets=()
[[ "${mode}" == all || "${mode}" == rhythm ]] && build_targets+=(rhythm-blend-data)
[[ "${mode}" == all || "${mode}" == harmony ]] && build_targets+=(harmonic-blend-data)
[[ "${mode}" == all || "${mode}" == modulation ]] && build_targets+=(modulation-blend-data)
[[ "${mode}" == all || "${mode}" == structural ]] && build_targets+=(structural-modulation-data)
[[ "${mode}" == all || "${mode}" == learnable ]] && build_targets+=(learnable-modulation-data)
[[ "${mode}" == all || "${mode}" == ten-chord-bo ]] && build_targets+=(unconstrained-ten-chord-data)
[[ "${mode}" == all || "${mode}" == fixed-cardinality-random ]] && build_targets+=(fixed-cardinality-random-data)
[[ "${mode}" == all || "${mode}" == joint ]] && build_targets+=(joint-factorial-data)
[[ "${mode}" == bach-cem ]] && build_targets+=(bach-duration-window-cem)

if ((${#build_targets[@]} > 0)); then
  (
    cd "${mazzola_root}"
    "${cabal_command}" build "${build_targets[@]}" >/dev/null
  )
fi

generate_rhythm() {
  local output="${web_root}/src/generated/rhythmBlends.json"
  local temporary
  temporary="$(mktemp "${output}.XXXXXX")"
  trap 'rm -f "${temporary}"' RETURN
  (
    cd "${mazzola_root}"
    exporter="$("${cabal_command}" list-bin rhythm-blend-data)"
    "${exporter}" >"${temporary}"
  )
  node -e 'const fs=require("node:fs"); const value=JSON.parse(fs.readFileSync(process.argv[1], "utf8")); if (!Array.isArray(value) || value.length !== 6 || !value.every((search) => Array.isArray(search.results) && search.results.length === 8)) process.exit(1);' "${temporary}"
  mv "${temporary}" "${output}"
  trap - RETURN
  printf 'Generated %s\n' "${output}"
}

generate_harmony() {
  local output="${web_root}/src/generated/harmonicBlends.json"
  local temporary
  temporary="$(mktemp "${output}.XXXXXX")"
  trap 'rm -f "${temporary}"' RETURN
  (
    cd "${mazzola_root}"
    exporter="$("${cabal_command}" list-bin harmonic-blend-data)"
    "${exporter}" >"${temporary}"
  )
  node -e 'const fs=require("node:fs"); const value=JSON.parse(fs.readFileSync(process.argv[1], "utf8")); if (value?.schemaVersion !== 1 || value?.domain !== "functional-harmony" || !Array.isArray(value.searches) || value.searches.length !== 8 || !value.searches.every((search) => Array.isArray(search.results) && search.results.length === 8)) process.exit(1);' "${temporary}"
  mv "${temporary}" "${output}"
  trap - RETURN
  printf 'Generated %s\n' "${output}"
}

generate_modulation() {
  local output="${web_root}/src/generated/modulationBlends.json"
  local temporary
  temporary="$(mktemp "${output}.XXXXXX")"
  trap 'rm -f "${temporary}"' RETURN
  (
    cd "${mazzola_root}"
    exporter="$("${cabal_command}" list-bin modulation-blend-data)"
    "${exporter}" >"${temporary}"
  )
  node -e 'const fs=require("node:fs"); const value=JSON.parse(fs.readFileSync(process.argv[1], "utf8")); if (value?.schemaVersion !== 1 || value?.domain !== "pivot-modulation" || !Array.isArray(value.searches) || value.searches.length !== 1 || !value.searches.every((search) => Array.isArray(search.results) && search.results.length === 8)) process.exit(1);' "${temporary}"
  mv "${temporary}" "${output}"
  trap - RETURN
  printf 'Generated %s\n' "${output}"
}

generate_structural() {
  local output="${web_root}/src/generated/structuralModulations.json"
  local temporary
  temporary="$(mktemp "${output}.XXXXXX")"
  trap 'rm -f "${temporary}"' RETURN
  (
    cd "${mazzola_root}"
    exporter="$("${cabal_command}" list-bin structural-modulation-data)"
    "${exporter}" >"${temporary}"
  )
  node -e 'const fs=require("node:fs"); const value=JSON.parse(fs.readFileSync(process.argv[1], "utf8")); if (value?.schemaVersion !== 1 || value?.domain !== "structural-modulation" || !Array.isArray(value.searches) || value.searches.length !== 2 || !value.searches.every((search) => Array.isArray(search.results) && search.results.length === 8)) process.exit(1);' "${temporary}"
  mv "${temporary}" "${output}"
  trap - RETURN
  printf 'Generated %s\n' "${output}"
}

generate_learnable() {
  local output="${web_root}/src/generated/learnableModulations.json"
  local temporary
  temporary="$(mktemp "${output}.XXXXXX")"
  trap 'rm -f "${temporary}"' RETURN
  (
    cd "${mazzola_root}"
    exporter="$("${cabal_command}" list-bin learnable-modulation-data)"
    "${exporter}" >"${temporary}"
  )
  node -e 'const fs=require("node:fs"); const value=JSON.parse(fs.readFileSync(process.argv[1], "utf8")); const ranks=(value?.results ?? []).map(({rank})=>rank).join(","); if (value?.schemaVersion !== 1 || value?.domain !== "learnable-novelty-modulation" || value?.candidatePoolSize !== 128 || !Array.isArray(value.results) || value.results.length !== 16 || ranks !== "1,2,3,4,5,6,7,8,16,32,48,64,80,96,112,128") process.exit(1);' "${temporary}"
  (
    cd "${web_root}"
    node scripts/verify-learnable-parser.mjs "${temporary}"
  )
  mv "${temporary}" "${output}"
  trap - RETURN
  printf 'Generated %s\n' "${output}"
}

# Production ten-chord generation evaluates two 256-candidate arms and normally takes 10–14 minutes.
generate_ten_chord_bo() {
  local output="${web_root}/src/generated/unconstrainedTenChordBO.json"
  local temporary
  temporary="$(mktemp "${output}.XXXXXX")"
  trap 'rm -f "${temporary}"' RETURN
  (
    cd "${mazzola_root}"
    exporter="$("${cabal_command}" list-bin unconstrained-ten-chord-data)"
    "${exporter}" >"${temporary}"
  )
  (
    cd "${web_root}"
    node scripts/verify-ten-chord-parser.mjs "${temporary}"
  )
  mv "${temporary}" "${output}"
  trap - RETURN
  printf 'Generated %s\n' "${output}"
}

# Production fixed-cardinality generation scores five 512-candidate cohorts and takes a few minutes.
generate_fixed_cardinality_random() {
  local output="${web_root}/src/generated/fixedCardinalityRandom.json"
  local temporary
  temporary="$(mktemp "${output}.XXXXXX")"
  trap 'rm -f "${temporary}"' RETURN
  (
    cd "${mazzola_root}"
    exporter="$("${cabal_command}" list-bin fixed-cardinality-random-data)"
    "${exporter}" >"${temporary}"
  )
  (
    cd "${web_root}"
    FIXED_CARDINALITY_RANDOM_CORPUS="${temporary}" node scripts/verify-fixed-cardinality-random-parser.mjs "${temporary}"
  )
  mv "${temporary}" "${output}"
  trap - RETURN
  printf 'Generated %s\n' "${output}"
}

# This eight-island three-window search takes roughly 30 minutes and is
# intentionally opt-in rather than part of the aggregate `all` mode.
generate_bach_cem() {
  local output="${web_root}/src/generated/bachDurationWindowCem.json"
  local temporary
  temporary="$(mktemp "${output}.XXXXXX")"
  trap 'rm -f "${temporary}"' RETURN
  (
    cd "${mazzola_root}"
    exporter="$("${cabal_command}" list-bin bach-duration-window-cem)"
    "${exporter}" "${mazzola_root}/scripts/run-torch-epiplexity-worker.sh" "${temporary}"
  )
  node -e 'const fs=require("node:fs");const x=JSON.parse(fs.readFileSync(process.argv[1],"utf8"));if(x?.experiment!=="bach-bwv772-duration-window-island-cem-v1"||!Array.isArray(x.windows)||x.windows.map(w=>w.percent).join(",")!=="50,100,150"||!x.windows.every(w=>Array.isArray(w.published)&&w.published.length===4))process.exit(1)' "${temporary}"
  mv "${temporary}" "${output}"
  trap - RETURN
  printf 'Generated %s\n' "${output}"
}

publish_bach_generations() {
  local conditioned_source="${mazzola_root}/artifacts/bach-prefix-conditioned-cem/pilot-50/results.json"
  local tri_source="${mazzola_root}/artifacts/music21-bach-tri-objective-cem/pilot-50/results.json"
  local direct_source="${mazzola_root}/artifacts/bach-direct-epiplexity-cem/pilot-50/results.json"
  local conditioned_output="${web_root}/src/generated/bachPrefixConditionedPilot.json"
  local tri_output="${web_root}/src/generated/bachTriObjectivePilot.json"
  local direct_output="${web_root}/src/generated/bachDirectEpiplexityPilot.json"
  local conditioned_temporary tri_temporary direct_temporary
  conditioned_temporary="$(mktemp "${conditioned_output}.XXXXXX")"
  tri_temporary="$(mktemp "${tri_output}.XXXXXX")"
  direct_temporary="$(mktemp "${direct_output}.XXXXXX")"
  trap 'rm -f "${conditioned_temporary}" "${tri_temporary}" "${direct_temporary}"' RETURN
  cp "${conditioned_source}" "${conditioned_temporary}"
  cp "${tri_source}" "${tri_temporary}"
  cp "${direct_source}" "${direct_temporary}"
  node -e 'const fs=require("node:fs");const x=JSON.parse(fs.readFileSync(process.argv[1],"utf8"));if(x?.experiment!=="bach-bwv772-prefix-conditioned-cem-pilot-v1"||x?.windows?.length!==1||x.windows[0]?.percent!==50||x.windows[0]?.published?.length!==4)process.exit(1)' "${conditioned_temporary}"
  node -e 'const fs=require("node:fs");const x=JSON.parse(fs.readFileSync(process.argv[1],"utf8"));if(x?.experiment!=="bach-bwv772-music21-three-axis-cem-pilot-50-v1"||x?.windowPercent!==50||x?.publishedValidationFrontier?.length!==12||x?.policy?.scalarizationUsedForPublication!==false)process.exit(1)' "${tri_temporary}"
  node -e 'const fs=require("node:fs"),crypto=require("node:crypto");const b=fs.readFileSync(process.argv[1]),x=JSON.parse(b);if(crypto.createHash("sha256").update(b).digest("hex")!=="ae37de67f5594538fbb66f07641438039ed618894eb594f67f9f9afb26f47b47"||x?.experiment!=="bach-bwv772-direct-epiplexity-three-axis-cem-pilot-50-v1"||x?.windowPercent!==50||x?.publishedValidationFrontier?.length!==23||x?.policy?.scalarizationUsedForPublication!==false||!x.publishedValidationFrontier.every(c=>c.temporalLength===46&&c.score&&c.trace&&c.traceUsage))process.exit(1)' "${direct_temporary}"
  mv "${conditioned_temporary}" "${conditioned_output}"
  mv "${tri_temporary}" "${tri_output}"
  mv "${direct_temporary}" "${direct_output}"
  trap - RETURN
  printf 'Published %s\nPublished %s\nPublished %s\n' "${conditioned_output}" "${tri_output}" "${direct_output}"
}

publish_bach_v8_zero_rest() {
  local output="${web_root}/src/generated/bachV8ZeroRestMatched.json"
  local temporary
  temporary="$(mktemp "${output}.XXXXXX")"
  trap 'rm -f "${temporary}"' RETURN
  (
    cd "${web_root}"
    MAZZOLA_MODULATION_ROOT="${mazzola_root}" node scripts/publish-bach-v8-zero-rest.mjs "${temporary}"
    node scripts/verify-bach-v8-zero-rest-parser.mjs "${temporary}"
  )
  mv "${temporary}" "${output}"
  trap - RETURN
  printf 'Published %s\n' "${output}"
}

generate_joint() {
  local output="${web_root}/src/generated/jointFactorial.json"
  local temporary
  temporary="$(mktemp "${output}.XXXXXX")"
  trap 'rm -f "${temporary}"' RETURN
  (
    cd "${mazzola_root}"
    exporter="$("${cabal_command}" list-bin joint-factorial-data)"
    "${exporter}" >"${temporary}"
  )
  node -e 'const fs=require("node:fs"); const value=JSON.parse(fs.readFileSync(process.argv[1], "utf8")); const keys=new Set((value?.cells ?? []).map((cell) => `${cell.pitchLevel}-${cell.rhythmLevel}`)); if (value?.schemaVersion !== 1 || value?.domain !== "joint-pitch-rhythm" || !Array.isArray(value.cells) || value.cells.length !== 4 || keys.size !== 4) process.exit(1);' "${temporary}"
  mv "${temporary}" "${output}"
  trap - RETURN
  printf 'Generated %s\n' "${output}"
}

[[ "${mode}" == all || "${mode}" == rhythm ]] && generate_rhythm
[[ "${mode}" == all || "${mode}" == harmony ]] && generate_harmony
[[ "${mode}" == all || "${mode}" == modulation ]] && generate_modulation
[[ "${mode}" == all || "${mode}" == structural ]] && generate_structural
[[ "${mode}" == all || "${mode}" == learnable ]] && generate_learnable
[[ "${mode}" == all || "${mode}" == ten-chord-bo ]] && generate_ten_chord_bo
[[ "${mode}" == all || "${mode}" == fixed-cardinality-random ]] && generate_fixed_cardinality_random
[[ "${mode}" == all || "${mode}" == joint ]] && generate_joint
[[ "${mode}" == bach-cem ]] && generate_bach_cem
[[ "${mode}" == all || "${mode}" == bach-generations ]] && publish_bach_generations
[[ "${mode}" == all || "${mode}" == bach-v8-zero-rest ]] && publish_bach_v8_zero_rest
exit 0
