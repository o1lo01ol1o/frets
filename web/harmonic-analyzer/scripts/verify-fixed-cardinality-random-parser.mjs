import fs from "node:fs";
import { createServer } from "vite";

const server = await createServer({ server: { middlewareMode: true }, appType: "custom" });
try {
  const {
    averageRankSpearman,
    fixedCardinalityDiagnostics,
    fixedCardinalityRawSpace,
    parseFixedCardinalityRandomCorpus,
  } = await server.ssrLoadModule("/src/epiplexity/fixedCardinalityRandomData.ts");
  const {
    fixedCardinalityResultToMidiRoll,
  } = await server.ssrLoadModule("/src/epiplexity/fixedCardinalityRandomMidiRoll.ts");
  const { unconstrainedTenChordPlaybackVoices } = await server.ssrLoadModule(
    "/src/epiplexity/unconstrainedTenChordMidiRoll.ts",
  );
  const corpusPath = process.argv[2] ?? process.env.FIXED_CARDINALITY_RANDOM_CORPUS ?? "src/generated/fixedCardinalityRandom.json";
  const raw = JSON.parse(fs.readFileSync(corpusPath, "utf8"));
  const clone = () => structuredClone(raw);
  const mutate = (name, action) => {
    const value = clone();
    action(value);
    return [name, value, false];
  };
  const cases = [
    ["valid", raw, true],
    mutate("schema", (x) => { x.schemaVersion = 2; }),
    mutate("domain", (x) => { x.domain += "-drift"; }),
    mutate("observer-fingerprint", (x) => { x.observerFingerprint += "-mixed"; }),
    mutate("relation-fingerprint", (x) => { x.relationFingerprint += "-mixed"; }),
    mutate("sampler-fingerprint", (x) => { x.samplerFingerprint += "-mixed"; }),
    mutate("experiment-fingerprint", (x) => { x.experimentFingerprint += "-mixed"; }),
    mutate("attestation-contract", (x) => { delete x.attestationContract; }),
    mutate("unknown-top-key", (x) => { x.evidence = "unversioned"; }),
    mutate("license-widening", (x) => { x.provenance.license = "Apache-2.0"; }),
    mutate("commercial-claim", (x) => { x.provenance.commercialUseClaim = true; }),
    mutate("provenance-reference", (x) => { x.provenance.referenceCommit = "unknown"; }),
    mutate("unknown-provenance-key", (x) => { x.provenance.absoluteTonic = 0; }),
    mutate("bpm", (x) => { x.experiment.bpm = 73; }),
    mutate("duration", (x) => { x.experiment.durationBeatsPerChord = 2; }),
    mutate("cohort-budget", (x) => { x.experiment.cohortSizePerCardinality = 511; }),
    mutate("selected-budget", (x) => { x.experiment.selectedResultCountPerCardinality = 15; }),
    mutate("sample-budget", (x) => { x.experiment.samplesPerCandidate = 95; }),
    mutate("input-dimension", (x) => { x.experiment.inputDimension = 24; }),
    mutate("output-dimension", (x) => { x.experiment.outputDimension = 62; }),
    mutate("path-length", (x) => { x.experiment.pathLength = 9; }),
    mutate("cardinality-order", (x) => { x.experiment.cardinalities = [3, 2, 4, 5, 6]; }),
    mutate("cardinality-count", (x) => { x.experiment.cardinalities = [2, 3, 4, 5]; }),
    mutate("cardinality-nonarray", (x) => { x.experiment.cardinalities = 2; }),
    mutate("search-kind", (x) => { x.experiment.searchKind = "bayesian-optimization"; }),
    mutate("diagnostic-role", (x) => { x.experiment.diagnosticRole += "-objective"; }),
    mutate("sampling-kind", (x) => { x.experiment.samplingKind += "-uniform"; }),
    mutate("ranking-policy", (x) => { x.experiment.ranking = "ascending-primary-mean"; }),
    mutate("unknown-experiment-key", (x) => { x.experiment.tonic = "C"; }),
    mutate("cohort-missing", (x) => { x.cohorts = x.cohorts.slice(0, 4); }),
    mutate("cohort-reorder", (x) => { [x.cohorts[0], x.cohorts[1]] = [x.cohorts[1], x.cohorts[0]]; }),
    mutate("cohort-cardinality", (x) => { x.cohorts[0].cardinality = 3; }),
    mutate("cohort-size-field", (x) => { x.cohorts[0].cohortSize = 511; }),
    mutate("cohort-space-field", (x) => { x.cohorts[0].candidateSpaceCardinality = "1"; }),
    mutate("cohort-unknown-key", (x) => { x.cohorts[0].evidence = []; }),
    mutate("ranked-missing", (x) => { x.cohorts[0].rankedResults = x.cohorts[0].rankedResults.slice(0, 511); }),
    mutate("selected-missing", (x) => { x.cohorts[0].selectedResults = x.cohorts[0].selectedResults.slice(0, 15); }),
    mutate("rank-off-by-one", (x) => { x.cohorts[0].rankedResults[1].rank = 1; }),
    mutate("rank-zero", (x) => { x.cohorts[0].rankedResults[0].rank = 0; }),
    mutate("candidate-out-of-space", (x) => {
      x.cohorts[2].rankedResults[0].candidateIndex =
        (fixedCardinalityRawSpace(4) - 1n + 1n).toString() === String(fixedCardinalityRawSpace(4))
          ? fixedCardinalityRawSpace(4).toString()
          : fixedCardinalityRawSpace(4).toString();
    }),
    mutate("candidate-negative", (x) => { x.cohorts[0].rankedResults[0].candidateIndex = "-1"; }),
    mutate("candidate-leading-zero", (x) => { x.cohorts[0].rankedResults[0].candidateIndex = "01"; }),
    mutate("candidate-duplicate", (x) => {
      x.cohorts[0].rankedResults[1].candidateIndex = x.cohorts[0].rankedResults[0].candidateIndex;
    }),
    mutate("nine-chords", (x) => { x.cohorts[0].selectedResults[0].path.chords.pop(); }),
    mutate("eleven-chords", (x) => {
      x.cohorts[0].selectedResults[0].path.chords.push(structuredClone(x.cohorts[0].selectedResults[0].path.chords[0]));
    }),
    mutate("cardinality-mismatch", (x) => { x.cohorts[0].selectedResults[0].path.chords[0].cardinality = 3; }),
    mutate("chord-size-mismatch", (x) => {
      x.cohorts[0].selectedResults[0].path.chords[0].pitchClasses.push(0);
    }),
    mutate("duplicate-pitch", (x) => {
      x.cohorts[0].selectedResults[0].path.chords[0].pitchClasses[1] =
        x.cohorts[0].selectedResults[0].path.chords[0].pitchClasses[0];
    }),
    mutate("pitch-out-of-range", (x) => { x.cohorts[0].selectedResults[0].path.chords[0].pitchClasses[0] = 12; }),
    mutate("pitch-order", (x) => { x.cohorts[0].selectedResults[0].path.chords[0].pitchClasses.reverse(); }),
    mutate("adjacent-duplicate", (x) => {
      x.cohorts[0].selectedResults[0].path.chords[1] = structuredClone(x.cohorts[0].selectedResults[0].path.chords[0]);
    }),
    mutate("t12-noncanonical", (x) => {
      for (const chord of x.cohorts[0].selectedResults[0].path.chords) {
        chord.pitchClasses = chord.pitchClasses.map((p) => (p + 1) % 12).sort((a, b) => a - b);
      }
    }),
    mutate("path-id", (x) => { x.cohorts[0].selectedResults[0].canonicalPathId = "fixed-ten-path-fnv64-0000000000000000"; }),
    mutate("duplicate-path-id", (x) => {
      x.cohorts[0].rankedResults[1].canonicalPathId = x.cohorts[0].rankedResults[0].canonicalPathId;
    }),
    mutate("seed-shift", (x) => { x.cohorts[0].selectedResults[0].ensembleSeeds[0] = 7; }),
    mutate("seed-count", (x) => { x.cohorts[0].selectedResults[0].ensembleSeeds.pop(); }),
    mutate("member-count", (x) => { x.cohorts[0].selectedResults[0].ensembleMemberCount = 7; }),
    mutate("score-leak-negative", (x) => { x.cohorts[0].selectedResults[0].meanLearnableBits = -1; }),
    mutate("residual-negative", (x) => { x.cohorts[0].selectedResults[0].meanResidualSquare = -0.1; }),
    mutate("std-overflow", (x) => { x.cohorts[0].selectedResults[0].stdLearnableBits = Number.MAX_VALUE; }),
    mutate("score-nonfinite", (x) => { x.cohorts[0].selectedResults[0].meanLearnableBits = Infinity; }),
    mutate("rank-order-swap", (x) => {
      [x.cohorts[0].rankedResults[0], x.cohorts[0].rankedResults[1]] =
        [x.cohorts[0].rankedResults[1], x.cohorts[0].rankedResults[0]];
    }),
    mutate("rank-not-descending", (x) => { x.cohorts[0].rankedResults[1].meanLearnableBits += 0.5; }),
    mutate("selected-not-projection", (x) => {
      x.cohorts[0].selectedResults[0] = structuredClone(x.cohorts[0].rankedResults[1]);
      x.cohorts[0].selectedResults[0].rank = 1;
    }),
    mutate("selected-uncertainty-drift", (x) => {
      x.cohorts[0].selectedResults[0].stdLearnableBits += 0.000001;
    }),
    mutate("diagnostic-tonic-offset", (x) => {
      x.cohorts[0].selectedResults[0].diagnostics.coherenceTonicOffsetFromFirst += 1;
    }),
    mutate("diagnostic-covered", (x) => {
      x.cohorts[0].selectedResults[0].diagnostics.coveredNoteCount += 1;
    }),
    mutate("diagnostic-total", (x) => {
      x.cohorts[0].selectedResults[0].diagnostics.totalNoteCount = 21;
    }),
    mutate("diagnostic-contained-inconsistent", (x) => {
      const chords = x.cohorts[0].selectedResults[0].path.chords;
      const trueContained = fixedCardinalityDiagnostics(chords).containedChordCount;
      x.cohorts[0].selectedResults[0].diagnostics.containedChordCount = (trueContained + 1) % 11;
    }),
    mutate("diagnostic-contained-overflow", (x) => {
      x.cohorts[0].selectedResults[0].diagnostics.containedChordCount = 11;
    }),
    mutate("diagnostic-tertian-inconsistent", (x) => {
      const chords = x.cohorts[0].selectedResults[0].path.chords;
      const trueMatches = fixedCardinalityDiagnostics(chords).tertianMatchedChordCount;
      x.cohorts[0].selectedResults[0].diagnostics.tertianMatchedChordCount = (trueMatches + 1) % 11;
    }),
    mutate("diagnostic-tertian-offset", (x) => {
      x.cohorts[0].selectedResults[0].diagnostics.tertianTonicOffsetFromFirst = 12;
    }),
    mutate("diagnostic-ratio-drift", (x) => {
      x.cohorts[0].selectedResults[0].diagnostics.coverageRatio += 1e-6;
    }),
    mutate("diagnostic-ratio-inconsistent", (x) => {
      x.cohorts[0].selectedResults[0].diagnostics.containedChordRatio = 0.51;
    }),
    mutate("diagnostic-nonfinite", (x) => {
      x.cohorts[0].selectedResults[0].diagnostics.tertianMatchRatio = NaN;
    }),
    mutate("diagnostic-unknown-key", (x) => { x.cohorts[0].selectedResults[0].diagnostics.absoluteTonic = 0; }),
    mutate("gauge-leak", (x) => { x.cohorts[0].selectedResults[0].diagnostics.tonic = 0; }),
    mutate("path-unknown-key", (x) => { x.cohorts[0].selectedResults[0].path.absoluteTonic = 0; }),
    mutate("chord-unknown-key", (x) => { x.cohorts[0].selectedResults[0].path.chords[0].tonic = 0; }),
    mutate("summary-primary", (x) => { x.cohorts[0].summary.primaryScore.cohortMean += 0.1; }),
    mutate("summary-coverage-top", (x) => { x.cohorts[0].summary.coverageRatio.top32Mean += 0.1; }),
    mutate("summary-contained-spearman", (x) => {
      x.cohorts[0].summary.containedChordRatio.spearmanWithPrimary = 0.99;
    }),
    mutate("summary-spearman-out-of-range", (x) => {
      x.cohorts[0].summary.tertianMatchRatio.spearmanWithPrimary = 1.5;
    }),
    mutate("summary-nonfinite", (x) => { x.cohorts[0].summary.primaryScore.maximum = Infinity; }),
    mutate("summary-negative", (x) => { x.cohorts[0].summary.coverageRatio.cohortMean = -0.1; }),
    mutate("summary-unknown-key", (x) => { x.cohorts[0].summary.evidence = 0; }),
    mutate("metric-unknown-key", (x) => { x.cohorts[0].summary.coverageRatio.median = 0; }),
    mutate("summary-key-missing", (x) => { delete x.cohorts[0].summary.tertianMatchRatio; }),
    mutate("schema-string", (x) => { x.schemaVersion = "1"; }),
    mutate("domain-empty", (x) => { x.domain = ""; }),
    mutate("provenance-missing-key", (x) => { delete x.provenance.paper; }),
    mutate("provenance-url-drift", (x) => { x.provenance.referenceUrl += "/extra"; }),
    mutate("cohort-null", (x) => { x.cohorts = []; }),
    mutate("cohort-not-object", (x) => { x.cohorts[0] = 2; }),
    mutate("cohort-duplicate-cardinality", (x) => { x.cohorts[1] = structuredClone(x.cohorts[0]); }),
    mutate("ranked-not-array", (x) => { x.cohorts[0].rankedResults = {}; }),
    mutate("result-not-object", (x) => { x.cohorts[0].rankedResults[0] = "invalid"; }),
    mutate("result-unknown-key", (x) => { x.cohorts[0].rankedResults[0].heldOutScore = 0; }),
    mutate("candidate-nonstring", (x) => { x.cohorts[0].rankedResults[0].candidateIndex = 42; }),
    mutate("candidate-huge-index", (x) => {
      x.cohorts[0].rankedResults[0].candidateIndex = "9000000000000000000000000";
    }),
    mutate("path-missing-chords", (x) => { delete x.cohorts[0].rankedResults[0].path.chords; }),
    mutate("chord-no-cardinality", (x) => { delete x.cohorts[0].rankedResults[0].path.chords[0].cardinality; }),
    mutate("chord-pitch-noninteger", (x) => { x.cohorts[0].rankedResults[0].path.chords[0].pitchClasses[0] = 0.5; }),
    mutate("chord-pitch-negative", (x) => { x.cohorts[0].rankedResults[0].path.chords[0].pitchClasses[0] = -1; }),
    mutate("score-text", (x) => { x.cohorts[0].rankedResults[0].meanLearnableBits = "high"; }),
    mutate("seeds-nonarray", (x) => { x.cohorts[0].rankedResults[0].ensembleSeeds = 8; }),
    mutate("summary-not-object", (x) => { x.cohorts[0].summary = []; }),
    mutate("metric-not-object", (x) => { x.cohorts[0].summary.coverageRatio = null; }),
    mutate("primary-not-object", (x) => { x.cohorts[0].summary.primaryScore = 3; }),
    mutate("rank-fractional", (x) => { x.cohorts[0].rankedResults[0].rank = 1.5; }),
    mutate("rank-negative", (x) => { x.cohorts[0].rankedResults[0].rank = -3; }),
    mutate("covered-noninteger", (x) => { x.cohorts[0].rankedResults[0].diagnostics.coveredNoteCount = 6.5; }),
    mutate("total-below-covered", (x) => {
      x.cohorts[0].rankedResults[0].diagnostics.totalNoteCount =
        x.cohorts[0].rankedResults[0].diagnostics.coveredNoteCount - 1;
    }),
    mutate("contained-below-minimum", (x) => {
      const diagnosis = x.cohorts[0].rankedResults[0].diagnostics;
      diagnosis.coveredNoteCount = diagnosis.containedChordCount * 2 - 1;
    }),
    mutate("mean-residual-negative", (x) => { x.cohorts[0].rankedResults[0].meanResidualSquare = -1e-6; }),
  ];

  for (const cardinality of [2, 3, 4, 5, 6]) {
    const cohortIndex = cardinality - 2;
    cases.push(mutate(`cohort-attestation-k${cardinality}`, (x) => {
      x.cohorts[cohortIndex].rankedResults[0].meanResidualSquare += 1e-6;
    }));
    cases.push(mutate(`summary-attestation-k${cardinality}`, (x) => {
      x.cohorts[cohortIndex].summary.coverageRatio.cohortMean += 1e-6;
    }));
  }

  for (const [name, value, expected] of cases) {
    const parsed = parseFixedCardinalityRandomCorpus(value);
    if (parsed.ok !== expected) {
      throw new Error(`${name}: expected ok=${expected}, got ${parsed.ok}${parsed.ok ? "" : `\n${parsed.errors.join("\n")}`}`);
    }
  }

  const parsed = parseFixedCardinalityRandomCorpus(raw);
  if (!parsed.ok) throw new Error(`valid corpus failed playback verification:\n${parsed.errors.join("\n")}`);
  const quarterSeconds = 60 / parsed.value.experiment.bpm;
  let checkedAttestations = 0;
  let playedResults = 0;
  for (const cohort of parsed.value.cohorts) {
    const space = fixedCardinalityRawSpace(cohort.cardinality);
    for (const result of [...cohort.rankedResults, ...cohort.selectedResults]) {
      if (result.candidateIndex >= space) throw new Error(`${result.canonicalPathId}: candidate index left the exact raw space`);
      const roll = fixedCardinalityResultToMidiRoll(parsed.value, cohort.cardinality, result);
      if (roll.chordCount !== 10 || result.path.chords.length !== 10) throw new Error(`${result.canonicalPathId}: expected ten playback chords`);
      if (Math.abs(roll.sequence.totalSeconds - 10 * quarterSeconds) > 1e-9) throw new Error(`${result.canonicalPathId}: duration is not ten quarter notes`);
      const onsets = [...new Set(roll.sequence.events.map(({ onsetSeconds }) => onsetSeconds))];
      if (onsets.length !== 10 || onsets.some((onset, index) => Math.abs(onset - index * quarterSeconds) > 1e-9)) {
        throw new Error(`${result.canonicalPathId}: expected ten quarter-note onsets`);
      }
      if (roll.sequence.events.some(({ durationSeconds }) => Math.abs(durationSeconds - quarterSeconds) > 1e-9)) {
        throw new Error(`${result.canonicalPathId}: every voice must last exactly one quarter note`);
      }
      for (const [index, chord] of result.path.chords.entries()) {
        const voices = unconstrainedTenChordPlaybackVoices(chord);
        const support = [...new Set(voices.map(({ midi }) => midi % 12))].sort((a, b) => a - b);
        const onsetEvents = roll.sequence.events.filter(({ onsetSeconds }) => Math.abs(onsetSeconds - index * quarterSeconds) <= 1e-9);
        const soundedSupport = [...new Set(onsetEvents.flatMap(({ midiNotes }) => midiNotes.map((midi) => midi % 12)))].sort((a, b) => a - b);
        if (voices.length !== chord.pitchClasses.length || onsetEvents.length !== chord.pitchClasses.length ||
            support.join(",") !== chord.pitchClasses.join(",") || soundedSupport.join(",") !== chord.pitchClasses.join(",")) {
          throw new Error(`${result.canonicalPathId}: chord ${index + 1} support was not sounded exactly once`);
        }
      }
      playedResults += 1;
    }
    checkedAttestations += 2;
  }

  // Independent cross-check of one summary metric through the exported helpers.
  const k2 = parsed.value.cohorts[0];
  const scores = k2.rankedResults.map((result) => result.meanLearnableBits);
  const coverage = k2.rankedResults.map((result) => result.diagnostics.coverageRatio);
  const derivedSpearman = averageRankSpearman(scores, coverage);
  if (Math.abs(derivedSpearman - k2.summary.coverageRatio.spearmanWithPrimary) > 1e-9) {
    throw new Error(`independent Spearman cross-check drifted: ${derivedSpearman}`);
  }
  if (JSON.stringify(parsed.value.cohorts[0].rankedResults[0].diagnostics) !==
      JSON.stringify(fixedCardinalityDiagnostics(parsed.value.cohorts[0].rankedResults[0].path.chords))) {
    throw new Error("exported diagnostic helper disagrees with the parser recomputation");
  }

  console.log(`FIXED_CARDINALITY_PARSER_CASES_PASSED=${cases.length}`);
  console.log(`FIXED_CARDINALITY_STATIC_ATTESTATIONS_CHECKED=${checkedAttestations}`);
  console.log(`FIXED_CARDINALITY_PLAYED_RESULTS_CHECKED=${playedResults}`);
  console.log("FIXED_CARDINALITY_PLAYBACK_FORM=10 quarter-note onsets; every chord support sounded exactly once for k=2..6");
} finally {
  await server.close();
}
