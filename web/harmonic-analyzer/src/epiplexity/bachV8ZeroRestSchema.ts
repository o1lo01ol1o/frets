import type { BachCheckedScore } from "./bachDurationWindowCemData";
import { parseBachCheckedScore } from "./bachDurationWindowCemData";
import {
  addError,
  canonicalWireJson,
  isRecord,
  parseFiniteNumber,
  parseNonNegativeInteger,
  parsePositiveInteger,
  parseRational,
  parseString,
  type ExactRational,
} from "./boundaryParsing";

const EXPECTED_EXPERIMENT = "bach-v8-zero-rest-matched-exploration";
const EXPECTED_METRIC = "v8-full-context-generated-suffix-epiplexity-v1";
const EXPECTED_BACH_SOURCE = "2398bbbef2bd0ac8b2dadafd53eed7048d261289";
const EXPECTED_PAYLOAD_SHA256 = "fc4c5806954759795f6c4f3775f5008d4442ab93201c23178b77b5697436334a";
const EXPECTED_HASHES = {
  manifestSha256: "d27897e35c37decde2a035692da7a8025670dc41aaeeb205246926c681d55562",
  artifactSha256: "34928e8eb88af16683a6ff458f877d72430564f61899eeea478dafba90823f6b",
  cohortSha256: "92c5f8d5414ab8936329545cf266e841a5a484a0f3622acb26d00f59b103a84d",
  resultsSha256: "871834c95c22a374559da5afdf0e1abff0b613765cdb5158aeed525bc9010dd1",
  analysisSha256: "09acd465c23011ef28074f287913d973a35bd8cb4c406c672e939519dc2fc177",
  semanticReplaySha256: "ab8497f7376b82c98252ce7a42f937fea49e3f3b5b9eac4d3d6b929b0a3f65d2",
  sourceManifestFileSha256: "4720baf92cdddb23bd263018bf36e66d64682cd803309e54abe02e9072d02a97",
  sourceManifestSha256: "84c55f54b4f5675985b01eb446810a0537aa108049e0f3b929b22abd3b7d7cea",
  userAuthorizationSha256: "4ce7f7db06647d6b5c1ce75b44d9c41d8c22551604735a6ee5cc76b1e2f138f9",
} as const;
const OBSERVER_ROLES = ["guidance", "validation"] as const;

export type BachV8ObserverRole = (typeof OBSERVER_ROLES)[number];
export type BachV8ObserverScore = Readonly<{
  initializedBits: number;
  trainedBits: number;
  learnedGainBits: number;
  initializedRank: number;
  trainedRank: number;
  learnedGainRank: number;
  trainedPercentile: number;
}>;
export type BachV8CandidateDiagnostics = Readonly<{
  pitchRange: number;
  meanAbsoluteMelodicInterval: number;
  pitchRepetitionCount: number;
  restCount: number;
  soundedCount: number;
}>;
export type BachV8ZeroRestCandidate = Readonly<{
  kind: "actual" | "control";
  candidateId: string;
  controlIndex: number | null;
  globalSample: number | null;
  generatedOnsetEvents: number;
  generatedRestRows: 0;
  generatedRowCount: 24;
  structuralSha256: string;
  wireSha256: string;
  score: BachCheckedScore;
  diagnostics: BachV8CandidateDiagnostics;
  observers: Readonly<Record<BachV8ObserverRole, BachV8ObserverScore>>;
}>;
export type BachV8ZeroRestCorpus = Readonly<{
  experiment: typeof EXPECTED_EXPERIMENT;
  metricIdentity: typeof EXPECTED_METRIC;
  sourceBoundary: ExactRational;
  scoreExtent: ExactRational;
  rawTraceCount: 16_777_216;
  zeroRestRowWires: 10_337;
  trainedSpearmanRandom: number;
  candidates: readonly BachV8ZeroRestCandidate[];
}>;
export type BachV8ZeroRestParseResult =
  | Readonly<{ ok: true; value: BachV8ZeroRestCorpus }>
  | Readonly<{ ok: false; errors: readonly string[] }>;

const exactKeys = (
  value: Record<string, unknown>,
  expected: readonly string[],
  path: string,
  errors: string[],
): void => {
  const actual = Object.keys(value).sort();
  const canonical = [...expected].sort();
  if (actual.length !== canonical.length || actual.some((key, index) => key !== canonical[index])) {
    addError(errors, path, `expected exactly the keys ${canonical.join(", ")}`);
  }
};

const finiteNonNegative = (value: unknown, path: string, errors: string[]): number | undefined => {
  const parsed = parseFiniteNumber(value, path, errors);
  if (parsed === undefined) return undefined;
  return parsed >= 0 ? parsed : addError(errors, path, "expected a non-negative finite number");
};

const parseSha256 = (value: unknown, path: string, errors: string[]): string | undefined => {
  const parsed = parseString(value, path, errors);
  if (parsed === undefined) return undefined;
  return /^[0-9a-f]{64}$/.test(parsed)
    ? parsed
    : addError(errors, path, "expected a lowercase SHA-256 digest");
};

const parseExactRationalObject = (
  value: unknown,
  path: string,
  errors: string[],
): ExactRational | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected an exact-rational object");
  exactKeys(value, ["denominator", "numerator", "text"], path, errors);
  const rational = parseRational(value, path, errors);
  const text = parseString(value.text, `${path}.text`, errors);
  if (!rational || !text) return undefined;
  const expectedText = `${rational.numerator}/${rational.denominator}`;
  if (text !== expectedText) addError(errors, `${path}.text`, `expected ${expectedText}`);
  return rational;
};

const canonicalSha256 = async (
  value: unknown,
  path: string,
  errors: string[],
): Promise<string | undefined> => {
  try {
    if (!globalThis.crypto?.subtle) return addError(errors, path, "Web Crypto SHA-256 is unavailable");
    const bytes = new TextEncoder().encode(canonicalWireJson(value));
    const digest = await globalThis.crypto.subtle.digest("SHA-256", bytes);
    return [...new Uint8Array(digest)].map((byte) => byte.toString(16).padStart(2, "0")).join("");
  } catch {
    return addError(errors, path, "could not compute the canonical SHA-256 digest");
  }
};

const parseObserverScore = (
  value: unknown,
  path: string,
  errors: string[],
): BachV8ObserverScore | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected an observer score");
  exactKeys(value, ["initializedBits", "initializedRank", "learnedGainBits", "learnedGainRank", "trainedBits", "trainedPercentile", "trainedRank"], path, errors);
  const initializedBits = finiteNonNegative(value.initializedBits, `${path}.initializedBits`, errors);
  const trainedBits = finiteNonNegative(value.trainedBits, `${path}.trainedBits`, errors);
  const learnedGainBits = finiteNonNegative(value.learnedGainBits, `${path}.learnedGainBits`, errors);
  const initializedRank = parsePositiveInteger(value.initializedRank, `${path}.initializedRank`, errors);
  const trainedRank = parsePositiveInteger(value.trainedRank, `${path}.trainedRank`, errors);
  const learnedGainRank = parsePositiveInteger(value.learnedGainRank, `${path}.learnedGainRank`, errors);
  const trainedPercentile = finiteNonNegative(value.trainedPercentile, `${path}.trainedPercentile`, errors);
  if ([initializedRank, trainedRank, learnedGainRank].some((rank) => rank !== undefined && rank > 49)) {
    addError(errors, path, "observer ranks must lie in [1,49]");
  }
  if (trainedPercentile !== undefined && trainedPercentile > 1) {
    addError(errors, `${path}.trainedPercentile`, "must lie in [0,1]");
  }
  if (
    initializedBits !== undefined
    && trainedBits !== undefined
    && learnedGainBits !== undefined
    && Math.abs(initializedBits + learnedGainBits - trainedBits) > 1e-12
  ) {
    addError(errors, path, "trained bits must equal initialized bits plus learned gain");
  }
  if (
    initializedBits === undefined
    || trainedBits === undefined
    || learnedGainBits === undefined
    || initializedRank === undefined
    || trainedRank === undefined
    || learnedGainRank === undefined
    || trainedPercentile === undefined
  ) return undefined;
  return { initializedBits, trainedBits, learnedGainBits, initializedRank, trainedRank, learnedGainRank, trainedPercentile };
};

const parseDiagnostics = (
  value: unknown,
  path: string,
  errors: string[],
): BachV8CandidateDiagnostics | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected candidate diagnostics");
  exactKeys(value, ["meanAbsoluteMelodicInterval", "pitchRange", "pitchRepetitionCount", "restCount", "soundedCount"], path, errors);
  const pitchRange = parseNonNegativeInteger(value.pitchRange, `${path}.pitchRange`, errors);
  const meanAbsoluteMelodicInterval = finiteNonNegative(value.meanAbsoluteMelodicInterval, `${path}.meanAbsoluteMelodicInterval`, errors);
  const pitchRepetitionCount = parseNonNegativeInteger(value.pitchRepetitionCount, `${path}.pitchRepetitionCount`, errors);
  const restCount = parseNonNegativeInteger(value.restCount, `${path}.restCount`, errors);
  const soundedCount = parseNonNegativeInteger(value.soundedCount, `${path}.soundedCount`, errors);
  if (restCount !== undefined && restCount !== 0) addError(errors, `${path}.restCount`, "must equal zero under the matched condition");
  if (soundedCount !== undefined && soundedCount !== 24) addError(errors, `${path}.soundedCount`, "must equal 24 under the matched condition");
  if (
    pitchRange === undefined
    || meanAbsoluteMelodicInterval === undefined
    || pitchRepetitionCount === undefined
    || restCount === undefined
    || soundedCount === undefined
  ) return undefined;
  return { pitchRange, meanAbsoluteMelodicInterval, pitchRepetitionCount, restCount, soundedCount };
};

const parseCandidate = (
  value: unknown,
  index: number,
  path: string,
  errors: string[],
): BachV8ZeroRestCandidate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a zero-rest candidate");
  exactKeys(value, ["candidateId", "controlIndex", "diagnostics", "generatedOnsetEvents", "generatedRestRows", "generatedRowCount", "globalSample", "kind", "observers", "score", "structuralSha256", "wireSha256"], path, errors);
  const kind = value.kind === "actual" || value.kind === "control"
    ? value.kind
    : addError(errors, `${path}.kind`, "expected actual or control");
  const candidateId = parseString(value.candidateId, `${path}.candidateId`, errors);
  const controlIndex = value.controlIndex === null
    ? null
    : parseNonNegativeInteger(value.controlIndex, `${path}.controlIndex`, errors);
  const globalSample = value.globalSample === null
    ? null
    : parseNonNegativeInteger(value.globalSample, `${path}.globalSample`, errors);
  const generatedOnsetEvents = parsePositiveInteger(value.generatedOnsetEvents, `${path}.generatedOnsetEvents`, errors);
  const generatedRestRows = parseNonNegativeInteger(value.generatedRestRows, `${path}.generatedRestRows`, errors);
  const generatedRowCount = parsePositiveInteger(value.generatedRowCount, `${path}.generatedRowCount`, errors);
  const structuralSha256 = parseSha256(value.structuralSha256, `${path}.structuralSha256`, errors);
  const wireSha256 = parseSha256(value.wireSha256, `${path}.wireSha256`, errors);
  const score = parseBachCheckedScore(value.score, `${path}.score`, errors);
  const diagnostics = parseDiagnostics(value.diagnostics, `${path}.diagnostics`, errors);
  let guidance: BachV8ObserverScore | undefined;
  let validation: BachV8ObserverScore | undefined;
  if (!isRecord(value.observers)) {
    addError(errors, `${path}.observers`, "expected guidance and validation observers");
  } else {
    exactKeys(value.observers, OBSERVER_ROLES, `${path}.observers`, errors);
    guidance = parseObserverScore(value.observers.guidance, `${path}.observers.guidance`, errors);
    validation = parseObserverScore(value.observers.validation, `${path}.observers.validation`, errors);
  }
  if (generatedRestRows !== undefined && generatedRestRows !== 0) addError(errors, `${path}.generatedRestRows`, "must equal zero");
  if (generatedRowCount !== undefined && generatedRowCount !== 24) addError(errors, `${path}.generatedRowCount`, "must equal 24");
  if (generatedOnsetEvents !== undefined && generatedOnsetEvents > 16) addError(errors, `${path}.generatedOnsetEvents`, "must not exceed the 16-event decoder trace");
  if (score && Math.abs(score.end.value - 3) > 1e-12) addError(errors, `${path}.score.end`, "must equal three whole notes");
  if (kind === "actual") {
    if (index !== 0 || candidateId !== "bach-v8-zero-rest-actual-bach") addError(errors, path, "the actual Bach reference must be the first candidate");
    if (controlIndex !== null || globalSample !== null) addError(errors, path, "the actual reference cannot have control coordinates");
  }
  if (kind === "control") {
    if (controlIndex !== index - 1) addError(errors, `${path}.controlIndex`, "must be contiguous in retained cohort order");
    if (globalSample === null) addError(errors, `${path}.globalSample`, "a retained control requires a global sample");
    if (candidateId && globalSample !== null && candidateId !== `bach-v8-zero-rest-random-${globalSample}`) {
      addError(errors, `${path}.candidateId`, "does not match its global sample");
    }
  }
  if (
    !kind
    || !candidateId
    || controlIndex === undefined
    || globalSample === undefined
    || generatedOnsetEvents === undefined
    || generatedRestRows !== 0
    || generatedRowCount !== 24
    || !structuralSha256
    || !wireSha256
    || !score
    || !diagnostics
    || !guidance
    || !validation
  ) return undefined;
  return {
    kind,
    candidateId,
    controlIndex,
    globalSample,
    generatedOnsetEvents,
    generatedRestRows: 0,
    generatedRowCount: 24,
    structuralSha256,
    wireSha256,
    score,
    diagnostics,
    observers: { guidance, validation },
  };
};

const scorePrefixSignature = (candidate: BachV8ZeroRestCandidate, boundary: number): string =>
  candidate.score.voices
    .map((voice) => `${voice.voice}:${voice.spans
      .filter((span) => span.onset.value < boundary)
      .map((span) => `${span.onset.label}+${span.duration.label}:${span.cell.kind === "rest" ? "r" : `p${span.cell.pitch}`}`)
      .join("|")}`)
    .join(";");

const verifyCandidateRelations = (
  candidates: readonly BachV8ZeroRestCandidate[],
  sourceBoundary: ExactRational,
  errors: string[],
): void => {
  if (candidates.length !== 49) {
    addError(errors, "$.candidates", "expected the actual Bach reference and all 48 retained controls");
    return;
  }
  if (new Set(candidates.map((candidate) => candidate.candidateId)).size !== candidates.length) {
    addError(errors, "$.candidates", "candidate identities must be unique");
  }
  const expectedPrefix = scorePrefixSignature(candidates[0], sourceBoundary.value);
  candidates.forEach((candidate, index) => {
    const path = `$.candidates[${index}]`;
    if (scorePrefixSignature(candidate, sourceBoundary.value) !== expectedPrefix) {
      addError(errors, `${path}.score`, "source prefix differs from the actual Bach reference");
    }
    const generated = candidate.score.voices.flatMap((voice) =>
      voice.spans.filter((span) => span.onset.value >= sourceBoundary.value),
    );
    if (generated.length !== 24) addError(errors, `${path}.score`, "must contain exactly 24 generated rows after the source boundary");
    if (generated.some((span) => span.cell.kind !== "sounded")) addError(errors, `${path}.score`, "generated rows must contain no rests");
    const onsetCount = new Set(generated.map((span) => span.onset.label)).size;
    if (onsetCount !== candidate.generatedOnsetEvents) addError(errors, `${path}.generatedOnsetEvents`, "does not match the score suffix");
  });

  for (const role of OBSERVER_ROLES) {
    for (const field of ["initialized", "trained", "learnedGain"] as const) {
      const bitsKey = `${field}Bits` as const;
      const rankKey = `${field}Rank` as const;
      const sorted = [...candidates].sort((left, right) =>
        right.observers[role][bitsKey] - left.observers[role][bitsKey]
        || left.candidateId.localeCompare(right.candidateId),
      );
      sorted.forEach((candidate, rankIndex) => {
        const storedRank = candidate.observers[role][rankKey];
        if (storedRank !== rankIndex + 1) {
          addError(errors, `$.candidates.${candidate.candidateId}.observers.${role}.${rankKey}`, "does not match the complete cohort ordering");
        }
      });
    }
    const controls = candidates.filter((candidate) => candidate.kind === "control");
    candidates.forEach((candidate) => {
      const score = candidate.observers[role];
      const expectedPercentile = controls.filter((control) => control.observers[role].trainedBits <= score.trainedBits).length / controls.length;
      if (Math.abs(score.trainedPercentile - expectedPercentile) > 1e-12) {
        addError(errors, `$.candidates.${candidate.candidateId}.observers.${role}.trainedPercentile`, "does not match the retained control cohort");
      }
    });
  }
  const actual = candidates[0];
  if (
    actual.observers.guidance.trainedRank !== 1
    || actual.observers.validation.trainedRank !== 1
    || actual.observers.guidance.learnedGainRank !== 1
    || actual.observers.validation.learnedGainRank !== 1
  ) addError(errors, "$.candidates[0].observers", "actual Bach must rank first after training under both opened observer roles");
  if (actual.observers.guidance.initializedRank !== 12 || actual.observers.validation.initializedRank !== 12) {
    addError(errors, "$.candidates[0].observers", "actual Bach initialized rank must remain 12 of 49");
  }
};

export const parseBachV8ZeroRestCorpus = async (value: unknown): Promise<BachV8ZeroRestParseResult> => {
  const errors: string[] = [];
  if (!isRecord(value)) return { ok: false, errors: ["$: expected a browser corpus object"] };
  exactKeys(value, ["candidates", "condition", "counts", "evidence", "experiment", "exploratory", "kind", "metricIdentity", "observerAgreement", "payloadSha256", "postHoc", "retention", "source"], "$", errors);
  const payloadSha256 = parseSha256(value.payloadSha256, "$.payloadSha256", errors);
  const canonicalPayload = { ...value };
  delete canonicalPayload.payloadSha256;
  const computedPayloadSha256 = await canonicalSha256(canonicalPayload, "$.payloadSha256", errors);
  if (payloadSha256 && payloadSha256 !== EXPECTED_PAYLOAD_SHA256) addError(errors, "$.payloadSha256", "browser payload identity drifted");
  if (computedPayloadSha256 && computedPayloadSha256 !== EXPECTED_PAYLOAD_SHA256) addError(errors, "$.payloadSha256", "does not bind the canonical browser payload");
  if (value.kind !== "bach-v8-zero-rest-browser-corpus-v1") addError(errors, "$.kind", "unexpected browser corpus kind");
  if (value.experiment !== EXPECTED_EXPERIMENT) addError(errors, "$.experiment", "unexpected experiment identity");
  if (value.metricIdentity !== EXPECTED_METRIC) addError(errors, "$.metricIdentity", "unexpected metric identity");
  if (value.exploratory !== true || value.postHoc !== true) addError(errors, "$", "corpus must remain exploratory and post-hoc");

  if (!isRecord(value.condition)) addError(errors, "$.condition", "expected the matching condition");
  else {
    exactKeys(value.condition, ["filterOrder", "generatedRestRows", "generatedRowCount"], "$.condition", errors);
    if (value.condition.generatedRestRows !== 0 || value.condition.generatedRowCount !== 24) addError(errors, "$.condition", "expected exactly zero generated rest rows and 24 generated rows");
    if (!Array.isArray(value.condition.filterOrder) || value.condition.filterOrder.join("|") !== "generatedRowCount == 24|generatedRestRows == 0") addError(errors, "$.condition.filterOrder", "matching order drifted");
  }

  let rawTraceCount: 16_777_216 | undefined;
  let zeroRestRowWires: 10_337 | undefined;
  if (!isRecord(value.counts)) addError(errors, "$.counts", "expected cohort counts");
  else {
    exactKeys(value.counts, ["crossShardDuplicates", "distinctEligible", "eligibleRaw", "rawDecoded", "retained", "totalDuplicates", "withinShardDuplicates", "zeroRestRowWires"], "$.counts", errors);
    if (value.counts.rawDecoded === 16_777_216) rawTraceCount = 16_777_216;
    else addError(errors, "$.counts.rawDecoded", "expected 16,777,216 decoded traces");
    if (value.counts.zeroRestRowWires === 10_337) zeroRestRowWires = 10_337;
    else addError(errors, "$.counts.zeroRestRowWires", "expected 10,337 zero-rest wires");
    if (value.counts.eligibleRaw !== 48 || value.counts.distinctEligible !== 48 || value.counts.retained !== 48) addError(errors, "$.counts", "expected all 48 eligible controls to be distinct and retained");
    if (value.counts.totalDuplicates !== 0 || value.counts.withinShardDuplicates !== 0 || value.counts.crossShardDuplicates !== 0) addError(errors, "$.counts", "expected no duplicate controls");
  }

  let sourceBoundary: ExactRational | undefined;
  let scoreExtent: ExactRational | undefined;
  if (!isRecord(value.source)) addError(errors, "$.source", "expected source metadata");
  else {
    exactKeys(value.source, ["bachSourceCommit", "forwardDuration", "prefixExtent", "scoreExtent", "window"], "$.source", errors);
    if (value.source.bachSourceCommit !== EXPECTED_BACH_SOURCE) addError(errors, "$.source.bachSourceCommit", "unexpected BWV 772 source revision");
    if (value.source.window !== "Forward50Percent") addError(errors, "$.source.window", "expected the 50% forward window");
    sourceBoundary = parseExactRationalObject(value.source.prefixExtent, "$.source.prefixExtent", errors);
    const forwardDuration = parseExactRationalObject(value.source.forwardDuration, "$.source.forwardDuration", errors);
    scoreExtent = parseExactRationalObject(value.source.scoreExtent, "$.source.scoreExtent", errors);
    if (sourceBoundary && sourceBoundary.value !== 2) addError(errors, "$.source.prefixExtent", "must equal two whole notes");
    if (forwardDuration && forwardDuration.value !== 1) addError(errors, "$.source.forwardDuration", "must equal one whole note");
    if (scoreExtent && scoreExtent.value !== 3) addError(errors, "$.source.scoreExtent", "must equal three whole notes");
  }

  let trainedSpearmanRandom: number | undefined;
  if (!isRecord(value.observerAgreement)) addError(errors, "$.observerAgreement", "expected observer agreement");
  else {
    exactKeys(value.observerAgreement, ["trainedSpearmanRandom"], "$.observerAgreement", errors);
    trainedSpearmanRandom = parseFiniteNumber(value.observerAgreement.trainedSpearmanRandom, "$.observerAgreement.trainedSpearmanRandom", errors);
    if (trainedSpearmanRandom !== undefined && Math.abs(trainedSpearmanRandom - 0.9786148501953973) > 1e-15) addError(errors, "$.observerAgreement.trainedSpearmanRandom", "observer agreement drifted");
  }

  if (!isRecord(value.retention)) addError(errors, "$.retention", "expected retention policy");
  else {
    exactKeys(value.retention, ["maximum", "minimumForStableDescription", "order"], "$.retention", errors);
    if (value.retention.maximum !== 64 || value.retention.minimumForStableDescription !== 32 || value.retention.order !== "first globally distinct eligible Score by global trace identity") addError(errors, "$.retention", "retention policy drifted");
  }

  if (!isRecord(value.evidence)) addError(errors, "$.evidence", "expected bound evidence metadata");
  else {
    exactKeys(value.evidence, ["advancementGateApplied", "allManifestEntriesVerified", "analysisSha256", "artifactKind", "artifactSha256", "cohortSha256", "historicalG0ArtifactTreeUnchanged", "historicalV8ArtifactTreeUnchanged", "manifestEntryCount", "manifestSha256", "resultsSha256", "sealedObserverUsed", "semanticReplayAllEqual", "semanticReplaySha256", "sourceManifestFileSha256", "sourceManifestSha256", "sourceWireHashesVerified", "userAuthorizationSha256"], "$.evidence", errors);
    if (value.evidence.artifactKind !== "bach-v8-zero-rest-matched-artifact-v1") addError(errors, "$.evidence.artifactKind", "unexpected source artifact kind");
    if (value.evidence.manifestEntryCount !== 64) addError(errors, "$.evidence.manifestEntryCount", "expected all 64 evidence files");
    for (const [key, expected] of Object.entries(EXPECTED_HASHES)) {
      if (value.evidence[key] !== expected) addError(errors, `$.evidence.${key}`, "source evidence digest drifted");
    }
    if (value.evidence.allManifestEntriesVerified !== true || value.evidence.sourceWireHashesVerified !== true) addError(errors, "$.evidence", "publication did not verify every manifest entry and source score hash");
    if (value.evidence.semanticReplayAllEqual !== true || value.evidence.historicalG0ArtifactTreeUnchanged !== true || value.evidence.historicalV8ArtifactTreeUnchanged !== true) addError(errors, "$.evidence", "semantic replay or historical-tree invariants failed");
    if (value.evidence.sealedObserverUsed !== false || value.evidence.advancementGateApplied !== false) addError(errors, "$.evidence", "exploration unexpectedly used a sealed observer or advancement gate");
  }

  if (!Array.isArray(value.candidates)) addError(errors, "$.candidates", "expected a candidate array");
  const parsedCandidates = Array.isArray(value.candidates)
    ? value.candidates.map((candidate, index) => parseCandidate(candidate, index, `$.candidates[${index}]`, errors))
    : [];
  const candidates = parsedCandidates.filter((candidate): candidate is BachV8ZeroRestCandidate => candidate !== undefined);
  if (parsedCandidates.some((candidate) => candidate === undefined)) {
    return { ok: false, errors };
  }
  if (sourceBoundary) verifyCandidateRelations(candidates, sourceBoundary, errors);
  if (
    errors.length > 0
    || !sourceBoundary
    || !scoreExtent
    || rawTraceCount === undefined
    || zeroRestRowWires === undefined
    || trainedSpearmanRandom === undefined
  ) return { ok: false, errors };
  return {
    ok: true,
    value: {
      experiment: EXPECTED_EXPERIMENT,
      metricIdentity: EXPECTED_METRIC,
      sourceBoundary,
      scoreExtent,
      rawTraceCount,
      zeroRestRowWires,
      trainedSpearmanRandom,
      candidates,
    },
  };
};
