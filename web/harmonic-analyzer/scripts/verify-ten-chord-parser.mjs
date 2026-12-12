import fs from "node:fs";
import { createServer } from "vite";

const server = await createServer({ server: { middlewareMode: true }, appType: "custom" });
try {
  const { compareTenChordPrimaryRank, parseUnconstrainedTenChordCorpus } = await server.ssrLoadModule(
    "/src/epiplexity/unconstrainedTenChordData.ts",
  );
  const { unconstrainedTenChordPlaybackVoices, unconstrainedTenChordResultToMidiRoll } = await server.ssrLoadModule(
    "/src/epiplexity/unconstrainedTenChordMidiRoll.ts",
  );
  const corpusPath = process.argv[2] ?? "src/generated/unconstrainedTenChordBO.json";
  const raw = JSON.parse(fs.readFileSync(corpusPath, "utf8"));
  const clone = () => structuredClone(raw);
  const mutate = (name, action) => {
    const value = clone();
    action(value);
    return [name, value, false];
  };
  const tieOrder = [
    { observedMeanLearnableBits: 3, candidateIndex: 9n },
    { observedMeanLearnableBits: 3, candidateIndex: 2n },
    { observedMeanLearnableBits: 4, candidateIndex: 7n },
  ].sort(compareTenChordPrimaryRank).map(({ candidateIndex }) => candidateIndex);
  if (tieOrder.join(",") !== "7,2,9") {
    throw new Error(`primary ranking tie-break drifted: ${tieOrder.join(",")}`);
  }
  const cases = [
    ["valid", raw, true],
    mutate("schema", (x) => { x.schemaVersion = 2; }),
    mutate("domain", (x) => { x.domain += "-drift"; }),
    mutate("observer-fingerprint", (x) => { x.observerFingerprint += "-mixed"; }),
    mutate("relation-fingerprint", (x) => { x.relationFingerprint += "-mixed"; }),
    mutate("sampler-fingerprint", (x) => { x.samplerFingerprint += "-mixed"; }),
    mutate("chart-fingerprint", (x) => { x.chartFingerprint += "-mixed"; }),
    mutate("search-fingerprint", (x) => { x.searchFingerprint += "-mixed"; }),
    mutate("attestation-contract", (x) => { delete x.attestationContract; }),
    mutate("unknown-top-key", (x) => { x.evidence = "unversioned"; }),
    mutate("license-widening", (x) => { x.provenance.license = "Apache-2.0"; }),
    mutate("commercial-claim", (x) => { x.provenance.commercialUseClaim = true; }),
    mutate("provenance-reference", (x) => { x.provenance.referenceCommit = "unknown"; }),
    mutate("unknown-provenance-key", (x) => { x.provenance.absoluteTonic = 0; }),
    mutate("path-length-metadata", (x) => { x.experiment.pathLength = 9; }),
    mutate("cohort-budget", (x) => { x.experiment.proposalPoolActualSize = 1023; }),
    mutate("logical-budget", (x) => { x.experiment.logicalBudgetPerArm = 255; }),
    mutate("initial-budget", (x) => { x.experiment.initialDesignSize = 63; }),
    mutate("finalist-count", (x) => { x.experiment.selectedResultCountPerArm = 15; }),
    mutate("sample-budget", (x) => { x.experiment.samplesPerCandidate = 95; }),
    mutate("input-dimension", (x) => { x.experiment.inputDimension = 24; }),
    mutate("output-dimension", (x) => { x.experiment.outputDimension = 62; }),
    mutate("feature-dimension", (x) => { x.experiment.featureDimension = 128; }),
    mutate("bpm", (x) => { x.experiment.bpm = 73; }),
    mutate("duration", (x) => { x.experiment.durationBeatsPerChord = 2; }),
    mutate("candidate-bound", (x) => { x.arms[0].results[0].candidateIndex = x.experiment.candidateSpaceCardinality; }),
    mutate("candidate-negative", (x) => { x.arms[0].trace[2].candidateIndex = "-1"; }),
    mutate("candidate-leading-zero", (x) => { x.arms[0].trace[2].candidateIndex = "01"; }),
    mutate("nine-chords", (x) => { x.arms[0].results[0].path.chords.pop(); }),
    mutate("eleven-chords", (x) => { x.arms[0].results[0].path.chords.push(structuredClone(x.arms[0].results[0].path.chords[0])); }),
    mutate("cardinality", (x) => { x.arms[0].results[0].path.chords[0].cardinality = 4; }),
    mutate("duplicate-pitch", (x) => { x.arms[0].results[0].path.chords[0].pitchClasses[1] = x.arms[0].results[0].path.chords[0].pitchClasses[0]; }),
    mutate("pitch-out-of-range", (x) => { x.arms[0].results[0].path.chords[0].pitchClasses[0] = 12; }),
    mutate("pitch-order", (x) => { x.arms[0].results[0].path.chords[0].pitchClasses.reverse(); }),
    mutate("adjacent-duplicate", (x) => { x.arms[0].results[0].path.chords[1] = structuredClone(x.arms[0].results[0].path.chords[0]); }),
    mutate("t12-noncanonical", (x) => { x.arms[0].results[0].path.chords.forEach((chord) => { chord.pitchClasses = chord.pitchClasses.map((p) => (p + 1) % 12).sort((a, b) => a - b); }); }),
    mutate("path-id", (x) => { x.arms[0].results[0].canonicalPathId = "ten-path-fnv64-0000000000000000"; }),
    mutate("duplicate-path-id", (x) => { x.arms[0].trace[65].canonicalPathId = x.arms[0].trace[64].canonicalPathId; }),
    mutate("candidate-path-mapping", (x) => { x.arms[1].trace[0].canonicalPathId = x.arms[1].trace[64].canonicalPathId; }),
    mutate("primary-seed", (x) => { x.arms[0].results[0].ensemble[0].seed = 7; }),
    mutate("heldout-seed", (x) => { x.arms[0].results[0].heldOut.ensemble[0].seed = 0; }),
    mutate("heldout-fingerprint", (x) => { x.arms[0].results[0].heldOut.observerFingerprint += "-mixed"; }),
    mutate("primary-aggregate", (x) => { x.arms[0].results[0].meanLearnableBits += 0.1; }),
    mutate("heldout-aggregate", (x) => { x.arms[0].results[0].heldOut.stdLearnableBits += 0.1; }),
    mutate("primary-spectral-score", (x) => { x.arms[0].results[0].ensemble[0].learnableBits += 0.1; }),
    mutate("heldout-spectral-score", (x) => { x.arms[0].results[0].heldOut.ensemble[0].learnableBits += 0.1; }),
    mutate("singular-spectrum-length", (x) => { x.arms[0].results[0].ensemble[0].singularValues.pop(); }),
    mutate("singular-spectrum-order", (x) => { x.arms[0].results[0].ensemble[0].singularValues.reverse(); }),
    mutate("result-rank-order", (x) => { [x.arms[0].results[0], x.arms[0].results[1]] = [x.arms[0].results[1], x.arms[0].results[0]]; }),
    mutate("trace-observed-rank", (x) => { x.arms[0].trace[255].observedMeanLearnableBits = 100; }),
    mutate("trace-iteration", (x) => { x.arms[0].trace[65].iteration = 66; }),
    mutate("trace-arm", (x) => { x.arms[0].trace[65].arm = "equal-budget-random"; }),
    mutate("initial-fairness", (x) => { x.arms[1].trace[4].observedMeanLearnableBits += 0.1; }),
    mutate("initial-null-contract", (x) => { x.arms[0].trace[4].predictedMean = 1; }),
    mutate("bo-finite-prediction", (x) => { x.arms[0].trace[64].predictedMean = null; }),
    mutate("random-null-prediction", (x) => { x.arms[1].trace[64].acquisition = 1; }),
    mutate("ucb-contract", (x) => { x.arms[0].trace[64].acquisition += 0.2; }),
    mutate("latent-relative-tonic", (x) => { x.arms[0].results[0].latentAnalysis.steps[1].tonicOffsetFromFirst = 3; }),
    mutate("latent-motion", (x) => { x.arms[0].results[0].latentAnalysis.steps[1].tonicMotionFromPrevious = 2; }),
    mutate("latent-residual", (x) => { x.arms[0].results[0].latentAnalysis.steps[0].localResidual[0] = 1; }),
    mutate("latent-residual-range", (x) => { x.arms[0].results[0].latentAnalysis.steps[0].localResidual[0] = 2; }),
    mutate("latent-stack-range", (x) => { x.arms[0].results[0].latentAnalysis.steps[0].stackSize = 6; }),
    mutate("latent-cost", (x) => { x.arms[0].results[0].latentAnalysis.cost += 1; }),
    mutate("absolute-tonic", (x) => { x.arms[0].results[0].latentAnalysis.steps[0].tonic = 0; }),
    mutate("bo-outcome", (x) => { x.boBeatRandomAtEqualBudget = true; }),
    mutate("rank-correlation", (x) => { x.initialRankCorrelation = 0.9; }),
    mutate("rank-correlation-nonfinite", (x) => { x.initialRankCorrelation = Infinity; }),
    mutate("score-nonfinite", (x) => { x.arms[0].results[0].meanResidualSquare = Infinity; }),
    mutate("singular-overflow", (x) => { x.arms[0].results[0].ensemble[0].singularValues[0] = Number.MAX_VALUE; }),
    mutate("unknown-result-key", (x) => { x.arms[0].results[0].evidence = []; }),
    mutate("unknown-trace-key", (x) => { x.arms[0].trace[0].score = 0; }),
  ];

  for (const [armIndex, arm] of raw.arms.entries()) {
    for (const [resultIndex] of arm.results.entries()) {
      cases.push(mutate(`static-attestation-arm-${armIndex + 1}-result-${resultIndex + 1}`, (x) => {
        x.arms[armIndex].results[resultIndex].meanResidualSquare += 1e-6;
      }));
    }
  }

  for (const [name, value, expected] of cases) {
    const parsed = parseUnconstrainedTenChordCorpus(value);
    if (parsed.ok !== expected) {
      throw new Error(`${name}: expected ok=${expected}, got ${parsed.ok}${parsed.ok ? "" : `\n${parsed.errors.join("\n")}`}`);
    }
  }

  const parsed = parseUnconstrainedTenChordCorpus(raw);
  if (!parsed.ok) throw new Error(`valid corpus failed playback verification:\n${parsed.errors.join("\n")}`);
  const quarterSeconds = 60 / parsed.value.experiment.bpm;
  for (const arm of parsed.value.arms) {
    for (const result of arm.results) {
      const roll = unconstrainedTenChordResultToMidiRoll(parsed.value, arm.kind, result);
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
    }
  }
  console.log(`TEN_CHORD_PARSER_CASES_PASSED=${cases.length}`);
  console.log("TEN_CHORD_STATIC_ATTESTATIONS_CHECKED=32");
  console.log("TEN_CHORD_PLAYBACK_FORM=10 quarter-note onsets; every chord support sounded exactly once");
} finally {
  await server.close();
}
