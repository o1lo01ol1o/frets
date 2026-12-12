import crypto from "node:crypto";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const scriptDirectory = path.dirname(fileURLToPath(import.meta.url));
const webRoot = path.resolve(scriptDirectory, "..");
const mazzolaRoot = process.env.MAZZOLA_MODULATION_ROOT
  ? path.resolve(process.env.MAZZOLA_MODULATION_ROOT)
  : path.resolve(webRoot, "../../..", "mazzola-modulation");
const artifactRoot = path.join(
  mazzolaRoot,
  "artifacts",
  "bach-v8-zero-rest-matched-exploration",
);
const output = path.resolve(
  process.argv[2] ?? path.join(webRoot, "src/generated/bachV8ZeroRestMatched.json"),
);

const fail = (message) => {
  throw new Error(`bach-v8-zero-rest publication: ${message}`);
};
const assert = (condition, message) => {
  if (!condition) fail(message);
};
const readBytes = (relativePath) => fs.readFileSync(path.join(artifactRoot, relativePath));
const readJson = (relativePath) => JSON.parse(readBytes(relativePath).toString("utf8"));
const sha256 = (bytes) => crypto.createHash("sha256").update(bytes).digest("hex");
const canonicalJson = (value) => {
  if (value === null || typeof value === "boolean" || typeof value === "number" || typeof value === "string") {
    return JSON.stringify(value);
  }
  if (Array.isArray(value)) return `[${value.map(canonicalJson).join(",")}]`;
  if (typeof value === "object") {
    return `{${Object.keys(value).sort().map((key) => `${JSON.stringify(key)}:${canonicalJson(value[key])}`).join(",")}}`;
  }
  fail(`canonical JSON cannot encode ${typeof value}`);
};
const walkFiles = (directory, prefix = "") => fs.readdirSync(directory, { withFileTypes: true }).flatMap((entry) => {
  const relativePath = prefix ? `${prefix}/${entry.name}` : entry.name;
  return entry.isDirectory()
    ? walkFiles(path.join(directory, entry.name), relativePath)
    : [relativePath];
});

const manifestRows = readBytes("MANIFEST.sha256")
  .toString("utf8")
  .trim()
  .split("\n")
  .map((line) => {
    const match = /^([0-9a-f]{64})  (.+)$/.exec(line);
    if (!match) fail(`malformed manifest row: ${line}`);
    const relativePath = match[2];
    assert(relativePath === path.posix.normalize(relativePath) && !relativePath.startsWith("../") && !path.posix.isAbsolute(relativePath), `unsafe manifest path: ${relativePath}`);
    return [relativePath, match[1]];
  });
assert(new Set(manifestRows.map(([relativePath]) => relativePath)).size === manifestRows.length, "manifest paths are not unique");
const manifest = new Map(manifestRows);
const fixedEvidence = new Set([
  "README.md",
  "analysis.json",
  "artifact.json",
  "cohort.json",
  "results.json",
  "semantic-replay.json",
  "source-manifest.json",
  "user-authorization.json",
]);
const replayPaths = [...manifest.keys()].filter((relativePath) => /^replays\/replay-\d{8}\.json$/.test(relativePath));
const shardPaths = [...manifest.keys()].filter((relativePath) => /^shards\/shard-0[0-7]\.json$/.test(relativePath));
assert(manifest.size === 64, `expected 64 manifest entries, found ${manifest.size}`);
assert(replayPaths.length === 48, `expected 48 replay files, found ${replayPaths.length}`);
assert(shardPaths.length === 8, `expected eight shard files, found ${shardPaths.length}`);
assert([...manifest.keys()].every((relativePath) => fixedEvidence.has(relativePath) || replayPaths.includes(relativePath) || shardPaths.includes(relativePath)), "manifest contains an unexpected evidence path");
const actualEvidencePaths = walkFiles(artifactRoot).filter((relativePath) => relativePath !== "MANIFEST.sha256").sort();
assert(actualEvidencePaths.join("\n") === [...manifest.keys()].sort().join("\n"), "artifact files do not exactly match the manifest path set");
for (const [relativePath, expected] of manifestRows) {
  assert(sha256(readBytes(relativePath)) === expected, `${relativePath} failed its SHA-256 binding`);
}

const cohort = readJson("cohort.json");
const results = readJson("results.json");
const analysis = readJson("analysis.json");
const artifact = readJson("artifact.json");
const semanticReplay = readJson("semantic-replay.json");
const sourceManifest = readJson("source-manifest.json");
const authorization = readJson("user-authorization.json");
const experiment = "bach-v8-zero-rest-matched-exploration";
const metricIdentity = "v8-full-context-generated-suffix-epiplexity-v1";

for (const [name, value] of Object.entries({ cohort, results, analysis, artifact })) {
  assert(value.experiment === experiment, `${name} experiment identity drifted`);
  assert(value.metricIdentity === metricIdentity, `${name} metric identity drifted`);
  assert(value.exploratory === true && value.postHoc === true, `${name} lost its exploratory post-hoc contract`);
}
assert(cohort.kind === "bach-v8-zero-rest-matched-cohort-v1", "unexpected cohort kind");
assert(results.kind === "bach-v8-zero-rest-matched-results-v1", "unexpected results kind");
assert(analysis.kind === "bach-v8-zero-rest-matched-analysis-v1", "unexpected analysis kind");
assert(artifact.kind === "bach-v8-zero-rest-matched-artifact-v1", "unexpected artifact kind");
assert(semanticReplay.kind === "bach-v8-zero-rest-semantic-replay-v1", "unexpected semantic replay kind");
assert(semanticReplay.allEqual === true && semanticReplay.retainedCount === 48, "semantic replay is incomplete or unequal");
assert(Array.isArray(semanticReplay.replays) && semanticReplay.replays.length === 48 && semanticReplay.replays.every((replay) => replay.equal === true), "not every retained control replayed equally");
assert(sourceManifest.kind === "bach-v8-zero-rest-matched-source-manifest-v1", "unexpected source-manifest kind");
assert(sourceManifest.sourceSha256 && typeof sourceManifest.sourceSha256 === "object" && !Array.isArray(sourceManifest.sourceSha256), "source-manifest hashes are absent");
const computedSourceManifestSha256 = sha256(Buffer.from(canonicalJson(sourceManifest.sourceSha256), "utf8"));
assert(sourceManifest.sourceManifestSha256 === computedSourceManifestSha256, "source-manifest self-binding failed");
assert(canonicalJson(artifact.sourceManifest) === canonicalJson(sourceManifest), "artifact source-manifest copy drifted");
assert(canonicalJson(artifact.authorization) === canonicalJson(authorization), "artifact authorization copy drifted");
assert(authorization.sourceManifestSha256 === computedSourceManifestSha256, "authorization source-manifest binding drifted");
assert(canonicalJson(authorization.sourceSha256) === canonicalJson(sourceManifest.sourceSha256), "authorization source hashes drifted");
assert(canonicalJson(artifact.files) === canonicalJson(Object.fromEntries(manifestRows.filter(([relativePath]) => relativePath !== "artifact.json"))), "artifact file map does not bind every non-self manifest entry");
const artifactPathPrefix = "artifacts/bach-v8-zero-rest-matched-exploration/";
assert(semanticReplay.replays.every((replay) => {
  if (typeof replay.path !== "string" || !replay.path.startsWith(artifactPathPrefix)) return false;
  const relativePath = replay.path.slice(artifactPathPrefix.length);
  return manifest.has(relativePath)
    && replay.sha256 === sha256(Buffer.from(canonicalJson(readJson(relativePath)), "utf8"));
}), "semantic replay paths or canonical hashes disagree with the retained replay files");
assert(new Set(semanticReplay.replays.map((replay) => replay.path)).size === 48, "semantic replay paths are not unique");
assert(authorization.exploratoryOnly === true, "authorization is no longer exploratory-only");
assert(authorization.conditionedExistingGaussianDecoderAuthorized === true, "conditioned decoder authorization is missing");
assert(authorization.adaptiveCemAuthorized === false, "adaptive CEM unexpectedly became authorized");
assert(authorization.modelTrainingAuthorized === false, "model training unexpectedly became authorized");
assert(authorization.sealedObserverAuthorized === false, "sealed observer unexpectedly became authorized");
assert(authorization.advancementDecisionAuthorized === false, "advancement unexpectedly became authorized");
assert(authorization.exactGeneratedRestRows === 0 && authorization.exactGeneratedRowCount === 24, "authorization condition drifted");
assert(cohort.condition.generatedRestRows === 0 && cohort.condition.generatedRowCount === 24, "cohort condition drifted");
assert(cohort.counts.rawDecoded === 16_777_216, "raw trace count drifted");
assert(cohort.counts.zeroRestRowWires === 10_337, "zero-rest wire count drifted");
assert(cohort.counts.eligibleRaw === 48 && cohort.counts.distinctEligible === 48 && cohort.counts.retained === 48, "retained cohort cardinality drifted");
assert(cohort.counts.totalDuplicates === 0, "cohort now contains duplicates");
assert(Array.isArray(cohort.random) && cohort.random.length === 48, "expected 48 retained controls");
assert(new Set(semanticReplay.replays.map((replay) => replay.candidateId)).size === 48, "semantic replay candidate identities are not unique");
assert(cohort.random.every((candidate) => semanticReplay.replays.some((replay) => replay.candidateId === candidate.candidateId)), "semantic replay does not cover every retained control");
assert(analysis.guidanceValidationTrainedSpearmanRandom === 0.9786148501953973, "observer agreement drifted");
assert(analysis.sealedObserverUsed === false && analysis.advancementGateApplied === false && analysis.advancementDecision === null, "analysis crossed its exploratory boundary");
assert(analysis.historicalG0ArtifactTreeUnchanged === true && analysis.historicalV8ArtifactTreeUnchanged === true, "historical artifact trees changed");

const scoreRows = (role) => {
  const rows = results.scores?.[role];
  assert(Array.isArray(rows) && rows.length === 49, `${role} must contain 49 score rows`);
  const byId = new Map(rows.map((row) => [row.candidate_id, row]));
  assert(byId.size === 49, `${role} candidate identities are not unique`);
  return byId;
};
const guidanceRows = scoreRows("generation-guidance");
const validationRows = scoreRows("generation-validation");
const diagnostics = new Map(analysis.candidateDiagnostics.map((row) => [row.candidateId, row]));
assert(diagnostics.size === 49, "candidate diagnostics must contain 49 unique rows");

const rationalObject = (pair, label) => {
  assert(Array.isArray(pair) && pair.length === 2, `${label} is not a rational pair`);
  const [numerator, denominator] = pair;
  assert(Number.isSafeInteger(numerator) && Number.isSafeInteger(denominator) && denominator > 0, `${label} is not a safe positive-denominator rational`);
  return {
    numerator: String(numerator),
    denominator: String(denominator),
    text: `${numerator}/${denominator}`,
  };
};
const loudness = { numerator: "3", denominator: "4", text: "3/4" };
const checkedScore = (rawScore, candidateId) => {
  assert(rawScore?.kind === "bach-v8-generated-score-v1", `${candidateId} has an unexpected score kind`);
  assert(rawScore.candidateId === candidateId, `${candidateId} score identity disagrees`);
  assert(rawScore.generatedRowCount === 24, `${candidateId} score row count drifted`);
  assert(Array.isArray(rawScore.voices) && rawScore.voices.length === 2, `${candidateId} must have two voices`);
  return {
    end: rationalObject(rawScore.scoreEnd, `${candidateId}.scoreEnd`),
    voices: rawScore.voices.map((voice, voiceIndex) => {
      assert(Number.isSafeInteger(voice.voiceId) && voice.voiceId >= 0, `${candidateId}.voices[${voiceIndex}] has an invalid voiceId`);
      assert(Array.isArray(voice.spans) && voice.spans.length > 0, `${candidateId}.voices[${voiceIndex}] has no spans`);
      return {
        voice: voice.voiceId,
        role: voice.role,
        spans: voice.spans.map((span, spanIndex) => {
          const cellPath = `${candidateId}.voices[${voiceIndex}].spans[${spanIndex}]`;
          assert(span.cell?.kind === "rest" || span.cell?.kind === "sounded", `${cellPath} has an invalid cell kind`);
          if (span.cell.kind === "sounded") {
            assert(Number.isSafeInteger(span.cell.pitch) && span.cell.pitch >= 0 && span.cell.pitch <= 127, `${cellPath} has an invalid MIDI pitch`);
          }
          return {
            onset: rationalObject(span.onset, `${cellPath}.onset`),
            duration: rationalObject(span.duration, `${cellPath}.duration`),
            cell: span.cell.kind === "rest"
              ? { kind: "rest" }
              : { kind: "sounded", pitch: span.cell.pitch, loudness },
          };
        }),
      };
    }),
  };
};
const rationalValue = (pair) => pair[0] / pair[1];
const generatedOnsetCount = (rawScore) => new Set(
  rawScore.voices.flatMap((voice) => voice.spans
    .filter((span) => span.cell.kind === "sounded" && rationalValue(span.onset) >= 2)
    .map((span) => rationalValue(span.onset))),
).size;

const rawCandidates = [
  { ...cohort.actual, kind: "actual", controlIndex: null, globalSample: null, generatedOnsetEvents: generatedOnsetCount(cohort.actual.score) },
  ...cohort.random.map((candidate, controlIndex) => ({ ...candidate, kind: "control", controlIndex, globalSample: candidate.globalSample })),
];
assert(new Set(rawCandidates.map((candidate) => candidate.candidateId)).size === 49, "cohort candidate identities are not unique");

const observerScore = (row, allRows) => {
  assert(row && row.initialized && row.trained, "observer row is incomplete");
  const initializedBits = row.initialized.median_bits;
  const trainedBits = row.trained.median_bits;
  const learnedGainBits = row.learned_gain_bits;
  for (const [name, value] of Object.entries({ initializedBits, trainedBits, learnedGainBits })) {
    assert(typeof value === "number" && Number.isFinite(value), `observer ${name} is not finite`);
  }
  assert(Math.abs(initializedBits + learnedGainBits - trainedBits) <= 1e-12, "observer learned-gain identity failed");
  const rank = (key) => [...allRows.values()]
    .sort((left, right) => right[key].median_bits - left[key].median_bits || left.candidate_id.localeCompare(right.candidate_id))
    .findIndex((candidate) => candidate.candidate_id === row.candidate_id) + 1;
  const randomRows = [...allRows.values()].filter((candidate) => candidate.candidate_id !== "bach-v8-zero-rest-actual-bach");
  return {
    initializedBits,
    trainedBits,
    learnedGainBits,
    initializedRank: rank("initialized"),
    trainedRank: rank("trained"),
    learnedGainRank: [...allRows.values()]
      .sort((left, right) => right.learned_gain_bits - left.learned_gain_bits || left.candidate_id.localeCompare(right.candidate_id))
      .findIndex((candidate) => candidate.candidate_id === row.candidate_id) + 1,
    trainedPercentile: randomRows.filter((candidate) => candidate.trained.median_bits <= trainedBits).length / randomRows.length,
  };
};

const candidates = rawCandidates.map((candidate) => {
  const candidateId = candidate.candidateId;
  const diagnostic = diagnostics.get(candidateId);
  const guidance = guidanceRows.get(candidateId);
  const validation = validationRows.get(candidateId);
  assert(diagnostic && guidance && validation, `${candidateId} is missing diagnostics or observer scores`);
  assert(candidate.generatedRestRows === 0, `${candidateId} does not satisfy zero generated rest rows`);
  assert(candidate.score.generatedRowCount === 24, `${candidateId} does not satisfy 24 generated rows`);
  const computedWireSha256 = sha256(Buffer.from(canonicalJson(candidate.score), "utf8"));
  assert(candidate.wireSha256 === computedWireSha256, `${candidateId} wire hash does not bind its score`);
  const structuralScore = { ...candidate.score, candidateId: "bach-v8-zero-rest-structural" };
  const computedStructuralSha256 = sha256(Buffer.from(canonicalJson(structuralScore), "utf8"));
  assert(candidate.structuralSha256 === computedStructuralSha256, `${candidateId} structural hash does not bind its score`);
  return {
    kind: candidate.kind,
    candidateId,
    controlIndex: candidate.controlIndex,
    globalSample: candidate.globalSample,
    generatedOnsetEvents: candidate.generatedOnsetEvents,
    generatedRestRows: candidate.generatedRestRows,
    generatedRowCount: candidate.score.generatedRowCount,
    structuralSha256: candidate.structuralSha256,
    wireSha256: candidate.wireSha256,
    score: checkedScore(candidate.score, candidateId),
    diagnostics: {
      pitchRange: diagnostic.pitchRange,
      meanAbsoluteMelodicInterval: diagnostic.meanAbsoluteMelodicInterval,
      pitchRepetitionCount: diagnostic.pitchRepetitionCount,
      restCount: diagnostic.restCount,
      soundedCount: diagnostic.soundedCount,
    },
    observers: {
      guidance: observerScore(guidance, guidanceRows),
      validation: observerScore(validation, validationRows),
    },
  };
});
assert(candidates[0].observers.guidance.trainedRank === 1, "actual Bach is not guidance rank 1");
assert(candidates[0].observers.validation.trainedRank === 1, "actual Bach is not validation rank 1");
assert(candidates[0].observers.guidance.initializedRank === 12 && candidates[0].observers.validation.initializedRank === 12, "actual Bach initialized rank drifted");

const browserPayload = {
  kind: "bach-v8-zero-rest-browser-corpus-v1",
  experiment,
  metricIdentity,
  exploratory: true,
  postHoc: true,
  condition: cohort.condition,
  counts: cohort.counts,
  source: {
    bachSourceCommit: cohort.source.bachSourceCommit,
    window: cohort.source.window,
    prefixExtent: rationalObject(cohort.source.prefixExtent, "source.prefixExtent"),
    forwardDuration: rationalObject(cohort.source.forwardDuration, "source.forwardDuration"),
    scoreExtent: rationalObject(cohort.source.scoreExtent, "source.scoreExtent"),
  },
  retention: cohort.retention,
  observerAgreement: {
    trainedSpearmanRandom: analysis.guidanceValidationTrainedSpearmanRandom,
  },
  evidence: {
    artifactKind: artifact.kind,
    manifestEntryCount: manifestRows.length,
    manifestSha256: sha256(readBytes("MANIFEST.sha256")),
    allManifestEntriesVerified: true,
    artifactSha256: manifest.get("artifact.json"),
    cohortSha256: manifest.get("cohort.json"),
    resultsSha256: manifest.get("results.json"),
    analysisSha256: manifest.get("analysis.json"),
    semanticReplaySha256: manifest.get("semantic-replay.json"),
    sourceManifestFileSha256: manifest.get("source-manifest.json"),
    sourceManifestSha256: computedSourceManifestSha256,
    userAuthorizationSha256: manifest.get("user-authorization.json"),
    semanticReplayAllEqual: semanticReplay.allEqual,
    sourceWireHashesVerified: true,
    historicalG0ArtifactTreeUnchanged: analysis.historicalG0ArtifactTreeUnchanged,
    historicalV8ArtifactTreeUnchanged: analysis.historicalV8ArtifactTreeUnchanged,
    sealedObserverUsed: analysis.sealedObserverUsed,
    advancementGateApplied: analysis.advancementGateApplied,
  },
  candidates,
};
const payloadSha256 = sha256(Buffer.from(canonicalJson(browserPayload), "utf8"));
const browserArtifact = { ...browserPayload, payloadSha256 };

fs.mkdirSync(path.dirname(output), { recursive: true });
fs.writeFileSync(output, `${JSON.stringify(browserArtifact)}\n`);
console.log(`Published ${output} (${candidates.length} candidates, ${fs.statSync(output).size} bytes, payload ${payloadSha256})`);
