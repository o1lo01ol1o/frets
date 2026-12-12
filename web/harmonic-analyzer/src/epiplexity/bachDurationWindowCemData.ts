import rawCorpus from "../generated/bachDurationWindowCem.json";
import {
  addError,
  isRecord,
  parseFiniteNumber,
  parseIntegerText,
  parseNonNegativeInteger,
  parsePositiveInteger,
  parseString,
  type ExactRational,
} from "./boundaryParsing";

const WINDOW_PERCENTS = [50, 100, 150] as const;
const STOP_REASONS = ["validation_patience", "maximum_iterations"] as const;
const EXPECTED_ROWS: Readonly<Record<BachWindowPercent, number>> = { 50: 552, 100: 744, 150: 936 };
const EXPECTED_TOTALS: Readonly<Record<BachWindowPercent, number>> = { 50: 3, 100: 4, 150: 5 };
const EXPECTED_TRACE_EVENTS: Readonly<Record<BachWindowPercent, number>> = { 50: 16, 100: 32, 150: 48 };
const EXPECTED_SOURCE_REVISION = "dfbb22aab8c35a585773b7d7e67fc45630cebc3d";
const OBSERVER_PREFIX = "learnable-novelty-v2;architecture=4x-affine-preactnorm-elu;prng=System.Random.StdGen@random-1.2.1.3;drawOrder=layer-major-row-major-weights-then-bias;initialization=uniform[-1,1]/sqrt(fan-in);";
const GUIDANCE_FINGERPRINT = `${OBSERVER_PREFIX}frozenMapGoldenFNV64=30ba4e212477f37f;width=24;ridge=0.1;eta=1.0;featureEpsilon=1.0e-8;preActEpsilon=1.0e-5;seeds=[0,1,2,3,4,5,6,7]`;
const VALIDATION_FINGERPRINT = `${OBSERVER_PREFIX}frozenMapGoldenFNV64=2c65040f4a0f814a;width=24;ridge=0.1;eta=1.0;featureEpsilon=1.0e-8;preActEpsilon=1.0e-5;seeds=[8,9,10,11,12,13,14,15]`;
const TEST_FINGERPRINT = `${OBSERVER_PREFIX}frozenMapGoldenFNV64=5b316393cb5b4808;width=24;ridge=0.1;eta=1.0;featureEpsilon=1.0e-8;preActEpsilon=1.0e-5;seeds=[16,17,18,19,20,21,22,23]`;

export type BachWindowPercent = (typeof WINDOW_PERCENTS)[number];
export type BachEstimate = Readonly<{
  meanLearnableBits: number;
  stdLearnableBits: number;
  meanResidualSquare: number;
}>;
export type BachScoreCell =
  | Readonly<{ kind: "rest" }>
  | Readonly<{ kind: "sounded"; pitch: number; loudness: ExactRational }>;
export type BachScoreSpan = Readonly<{
  onset: ExactRational;
  duration: ExactRational;
  cell: BachScoreCell;
}>;
export type BachScoreVoice = Readonly<{
  voice: number;
  spans: readonly BachScoreSpan[];
}>;
export type BachCheckedScore = Readonly<{
  end: ExactRational;
  voices: readonly BachScoreVoice[];
}>;
export type BachPublishedCandidate = Readonly<{
  candidateId: string;
  island: number;
  iteration: number;
  sample: number;
  generatedOnsetEvents: number;
  guidance: BachEstimate;
  validation: BachEstimate;
  sealedTest: BachEstimate;
  score: BachCheckedScore;
}>;
export type BachIslandSummary = Readonly<{
  island: number;
  completedIterations: number;
  stopReason: (typeof STOP_REASONS)[number];
  archiveSize: number;
  checkpointIteration: number;
  checkpointValidationBits: number;
}>;
export type BachWindowResult = Readonly<{
  percent: BachWindowPercent;
  forwardDuration: ExactRational;
  totalDuration: ExactRational;
  relationFingerprint: string;
  relationRows: number;
  wallClockMicros: number;
  wallClockSeconds: number;
  rounds: number;
  islands: readonly BachIslandSummary[];
  published: readonly BachPublishedCandidate[];
}>;
export type BachDurationWindowCorpus = Readonly<{
  experiment: "bach-bwv772-duration-window-island-cem-v1";
  source: BachCheckedScore;
  sourceDuration: ExactRational;
  islandsPerWindow: 8;
  populationPerIsland: 256;
  windows: readonly BachWindowResult[];
}>;
export type BachDurationCorpusParseResult =
  | Readonly<{ ok: true; value: BachDurationWindowCorpus }>
  | Readonly<{ ok: false; errors: readonly string[] }>;

const exactKeys = (value: Record<string, unknown>, expected: readonly string[], path: string, errors: string[]): void => {
  const actual = Object.keys(value).sort();
  const canonical = [...expected].sort();
  if (actual.length !== canonical.length || actual.some((key, index) => key !== canonical[index])) {
    addError(errors, path, `expected exactly the keys ${canonical.join(", ")}`);
  }
};

const finiteNonNegative = (value: unknown, path: string, errors: string[]): number | undefined => {
  const parsed = parseFiniteNumber(value, path, errors);
  if (parsed === undefined) return undefined;
  return parsed >= 0 ? parsed : addError(errors, path, "expected a non-negative number");
};

const parseRational = (value: unknown, path: string, errors: string[]): ExactRational | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected an exact-rational object");
  exactKeys(value, ["numerator", "denominator", "text"], path, errors);
  const numerator = parseIntegerText(value.numerator, `${path}.numerator`, errors);
  const denominator = parseIntegerText(value.denominator, `${path}.denominator`, errors);
  const text = parseString(value.text, `${path}.text`, errors);
  if (numerator === undefined || denominator === undefined || text === undefined) return undefined;
  if (denominator <= 0n) return addError(errors, `${path}.denominator`, "must be positive");
  if (text !== `${numerator}/${denominator}`) addError(errors, `${path}.text`, "must be the canonical numerator/denominator rendering");
  const numeric = Number(numerator) / Number(denominator);
  if (!Number.isFinite(numeric)) return addError(errors, path, "is outside the browser numeric range");
  return { numerator, denominator, value: numeric, label: denominator === 1n ? `${numerator}` : `${numerator}/${denominator}` };
};

const parseEstimate = (value: unknown, path: string, errors: string[]): BachEstimate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected an observer estimate");
  exactKeys(value, ["meanLearnableBits", "stdLearnableBits", "meanResidualSquare"], path, errors);
  const meanLearnableBits = finiteNonNegative(value.meanLearnableBits, `${path}.meanLearnableBits`, errors);
  const stdLearnableBits = finiteNonNegative(value.stdLearnableBits, `${path}.stdLearnableBits`, errors);
  const meanResidualSquare = finiteNonNegative(value.meanResidualSquare, `${path}.meanResidualSquare`, errors);
  return meanLearnableBits === undefined || stdLearnableBits === undefined || meanResidualSquare === undefined
    ? undefined
    : { meanLearnableBits, stdLearnableBits, meanResidualSquare };
};

const parseCell = (value: unknown, path: string, errors: string[]): BachScoreCell | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a score cell");
  if (value.kind === "rest") {
    exactKeys(value, ["kind"], path, errors);
    return { kind: "rest" };
  }
  if (value.kind === "sounded") {
    exactKeys(value, ["kind", "pitch", "loudness"], path, errors);
    const pitch = parseNonNegativeInteger(value.pitch, `${path}.pitch`, errors);
    const loudness = parseRational(value.loudness, `${path}.loudness`, errors);
    if (pitch === undefined || !loudness) return undefined;
    if (pitch > 127) addError(errors, `${path}.pitch`, "must fit browser MIDI [0,127]");
    if (loudness.value <= 0) addError(errors, `${path}.loudness`, "must be positive");
    return { kind: "sounded", pitch, loudness };
  }
  return addError(errors, `${path}.kind`, "expected rest or sounded");
};

const parseSpan = (value: unknown, path: string, errors: string[]): BachScoreSpan | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a score span");
  exactKeys(value, ["onset", "duration", "cell"], path, errors);
  const onset = parseRational(value.onset, `${path}.onset`, errors);
  const duration = parseRational(value.duration, `${path}.duration`, errors);
  const cell = parseCell(value.cell, `${path}.cell`, errors);
  if (!onset || !duration || !cell) return undefined;
  if (onset.value < 0) addError(errors, `${path}.onset`, "must be non-negative");
  if (duration.value <= 0) addError(errors, `${path}.duration`, "must be positive");
  return { onset, duration, cell };
};

const parseRole = (value: unknown, path: string, errors: string[]): void => {
  if (!isRecord(value)) {
    addError(errors, path, "expected a voice-role object");
    return;
  }
  if (value.kind === "numberedPart") {
    exactKeys(value, ["kind", "part"], path, errors);
    parseNonNegativeInteger(value.part, `${path}.part`, errors);
    return;
  }
  if (["unlabelled", "bass", "tenor", "alto", "soprano"].includes(String(value.kind))) {
    exactKeys(value, ["kind"], path, errors);
    return;
  }
  addError(errors, `${path}.kind`, "expected a checked voice role");
};

const parseVoice = (value: unknown, path: string, errors: string[]): BachScoreVoice | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a score voice");
  exactKeys(value, ["voice", "role", "spans"], path, errors);
  const voice = parseNonNegativeInteger(value.voice, `${path}.voice`, errors);
  parseRole(value.role, `${path}.role`, errors);
  if (!Array.isArray(value.spans) || value.spans.length === 0) return addError(errors, `${path}.spans`, "expected non-empty spans");
  const spans = value.spans.map((span, index) => parseSpan(span, `${path}.spans[${index}]`, errors));
  if (voice === undefined || spans.some((span) => span === undefined)) return undefined;
  const checked = spans as BachScoreSpan[];
  checked.forEach((span, index) => {
    const prior = checked[index - 1];
    if (index === 0 && Math.abs(span.onset.value) > 1e-9) addError(errors, `${path}.spans[0].onset`, "must start at zero");
    if (prior && Math.abs(prior.onset.value + prior.duration.value - span.onset.value) > 1e-9) {
      addError(errors, `${path}.spans[${index}].onset`, "must be exactly contiguous");
    }
    if (prior?.cell.kind === "rest" && span.cell.kind === "rest") addError(errors, `${path}.spans[${index}]`, "adjacent rests are non-canonical");
  });
  return { voice, spans: checked };
};

export const parseBachCheckedScore = (value: unknown, path: string, errors: string[]): BachCheckedScore | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a checked score");
  exactKeys(value, ["end", "voices"], path, errors);
  const end = parseRational(value.end, `${path}.end`, errors);
  if (!Array.isArray(value.voices) || value.voices.length !== 2) return addError(errors, `${path}.voices`, "expected exactly two stable voices");
  const voices = value.voices.map((voice, index) => parseVoice(voice, `${path}.voices[${index}]`, errors));
  if (!end || voices.some((voice) => voice === undefined)) return undefined;
  const checked = voices as BachScoreVoice[];
  if (new Set(checked.map((voice) => voice.voice)).size !== checked.length) addError(errors, `${path}.voices`, "voice identities must be unique");
  checked.forEach((voice, index) => {
    const final = voice.spans[voice.spans.length - 1];
    if (!final || Math.abs(final.onset.value + final.duration.value - end.value) > 1e-9) {
      addError(errors, `${path}.voices[${index}]`, "must share the declared score endpoint");
    }
  });
  return { end, voices: checked };
};

const parseTraceMatrix = (
  value: unknown,
  rows: number,
  path: string,
  errors: string[],
  predicate: (item: unknown) => boolean,
  expected: string,
): void => {
  if (!Array.isArray(value) || value.length !== rows) {
    addError(errors, path, `expected exactly ${rows} rows`);
    return;
  }
  value.forEach((row, rowIndex) => {
    if (!Array.isArray(row) || row.length !== 6) addError(errors, `${path}[${rowIndex}]`, "expected exactly six lanes");
    else row.forEach((item, lane) => {
      if (!predicate(item)) addError(errors, `${path}[${rowIndex}][${lane}]`, expected);
    });
  });
};

const parsePublished = (
  value: unknown,
  percent: BachWindowPercent,
  expectedEnd: number,
  path: string,
  errors: string[],
): BachPublishedCandidate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a published candidate");
  exactKeys(value, ["candidateId", "island", "iteration", "sample", "generatedOnsetEvents", "guidance", "validation", "sealedTest", "trace", "traceUsage", "score"], path, errors);
  const candidateId = parseString(value.candidateId, `${path}.candidateId`, errors);
  const island = parseNonNegativeInteger(value.island, `${path}.island`, errors);
  const iteration = parseNonNegativeInteger(value.iteration, `${path}.iteration`, errors);
  const sample = parseNonNegativeInteger(value.sample, `${path}.sample`, errors);
  const generatedOnsetEvents = parsePositiveInteger(value.generatedOnsetEvents, `${path}.generatedOnsetEvents`, errors);
  const guidance = parseEstimate(value.guidance, `${path}.guidance`, errors);
  const validation = parseEstimate(value.validation, `${path}.validation`, errors);
  const sealedTest = parseEstimate(value.sealedTest, `${path}.sealedTest`, errors);
  const score = parseBachCheckedScore(value.score, `${path}.score`, errors);
  const traceRows = EXPECTED_TRACE_EVENTS[percent];
  parseTraceMatrix(value.trace, traceRows, `${path}.trace`, errors, (item) => typeof item === "number" && Number.isFinite(item), "expected a finite number");
  parseTraceMatrix(value.traceUsage, traceRows, `${path}.traceUsage`, errors, (item) => typeof item === "boolean", "expected a boolean");
  if (island !== undefined && island > 7) addError(errors, `${path}.island`, "must lie in [0,7]");
  if (sample !== undefined && sample > 255) addError(errors, `${path}.sample`, "must lie in [0,255]");
  if (generatedOnsetEvents !== undefined && generatedOnsetEvents > traceRows) addError(errors, `${path}.generatedOnsetEvents`, "exceeds trace capacity");
  if (score && Math.abs(score.end.value - expectedEnd) > 1e-9) addError(errors, `${path}.score.end`, `must equal ${expectedEnd}`);
  if (!candidateId || island === undefined || iteration === undefined || sample === undefined || generatedOnsetEvents === undefined || !guidance || !validation || !sealedTest || !score) return undefined;
  return { candidateId, island, iteration, sample, generatedOnsetEvents, guidance, validation, sealedTest, score };
};

const parseRound = (value: unknown, expectedIndex: number, path: string, errors: string[]): void => {
  if (!isRecord(value)) {
    addError(errors, path, "expected a round timing");
    return;
  }
  exactKeys(value, ["round", "activeIslands", "candidateCount", "decodeMicros", "guidanceMicros", "validationMicros", "totalMicros"], path, errors);
  const round = parseNonNegativeInteger(value.round, `${path}.round`, errors);
  const active = parsePositiveInteger(value.activeIslands, `${path}.activeIslands`, errors);
  const candidates = parsePositiveInteger(value.candidateCount, `${path}.candidateCount`, errors);
  const decode = parseNonNegativeInteger(value.decodeMicros, `${path}.decodeMicros`, errors);
  const guidance = parseNonNegativeInteger(value.guidanceMicros, `${path}.guidanceMicros`, errors);
  const validation = parseNonNegativeInteger(value.validationMicros, `${path}.validationMicros`, errors);
  const total = parsePositiveInteger(value.totalMicros, `${path}.totalMicros`, errors);
  if (round !== undefined && round !== expectedIndex) addError(errors, `${path}.round`, "must be contiguous from zero");
  if (active !== undefined && active > 8) addError(errors, `${path}.activeIslands`, "must lie in [1,8]");
  if (active !== undefined && candidates !== undefined && candidates !== active * 256) addError(errors, `${path}.candidateCount`, "must equal active islands × 256");
  if (decode !== undefined && guidance !== undefined && validation !== undefined && total !== undefined && total < decode + guidance + validation) {
    addError(errors, `${path}.totalMicros`, "must include all measured phases");
  }
};

const parseIslandIteration = (value: unknown, expectedIndex: number, path: string, errors: string[]): void => {
  if (!isRecord(value)) {
    addError(errors, path, "expected an island iteration summary");
    return;
  }
  exactKeys(value, ["iteration", "archiveSize", "guidanceBestBits", "guidanceTopMeanBits", "validationBestBits", "staleCount"], path, errors);
  const iteration = parseNonNegativeInteger(value.iteration, `${path}.iteration`, errors);
  parsePositiveInteger(value.archiveSize, `${path}.archiveSize`, errors);
  finiteNonNegative(value.guidanceBestBits, `${path}.guidanceBestBits`, errors);
  finiteNonNegative(value.guidanceTopMeanBits, `${path}.guidanceTopMeanBits`, errors);
  finiteNonNegative(value.validationBestBits, `${path}.validationBestBits`, errors);
  const stale = parseNonNegativeInteger(value.staleCount, `${path}.staleCount`, errors);
  if (iteration !== undefined && iteration !== expectedIndex) addError(errors, `${path}.iteration`, "must be contiguous from zero");
  if (stale !== undefined && stale > 4) addError(errors, `${path}.staleCount`, "must not exceed patience four");
};

const parseIsland = (value: unknown, path: string, errors: string[]): BachIslandSummary | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected an island summary");
  exactKeys(value, ["island", "completedIterations", "stopReason", "archiveSize", "checkpointIteration", "checkpointValidationBits", "iterations"], path, errors);
  const island = parseNonNegativeInteger(value.island, `${path}.island`, errors);
  const completedIterations = parsePositiveInteger(value.completedIterations, `${path}.completedIterations`, errors);
  const archiveSize = parsePositiveInteger(value.archiveSize, `${path}.archiveSize`, errors);
  const checkpointIteration = parseNonNegativeInteger(value.checkpointIteration, `${path}.checkpointIteration`, errors);
  const checkpointValidationBits = finiteNonNegative(value.checkpointValidationBits, `${path}.checkpointValidationBits`, errors);
  const stopReason = typeof value.stopReason === "string" && STOP_REASONS.includes(value.stopReason as (typeof STOP_REASONS)[number])
    ? value.stopReason as (typeof STOP_REASONS)[number]
    : addError(errors, `${path}.stopReason`, "expected a checked stopping reason");
  if (!Array.isArray(value.iterations) || value.iterations.length !== completedIterations) addError(errors, `${path}.iterations`, "must contain one summary per completed iteration");
  else value.iterations.forEach((iteration, index) => parseIslandIteration(iteration, index, `${path}.iterations[${index}]`, errors));
  if (island !== undefined && island > 7) addError(errors, `${path}.island`, "must lie in [0,7]");
  if (completedIterations !== undefined && (completedIterations < 5 || completedIterations > 30)) addError(errors, `${path}.completedIterations`, "must lie in [5,30]");
  if (completedIterations !== undefined && archiveSize !== undefined && archiveSize !== completedIterations * 256) addError(errors, `${path}.archiveSize`, "must equal completed iterations × population 256");
  if (completedIterations !== undefined && checkpointIteration !== undefined && checkpointIteration >= completedIterations) addError(errors, `${path}.checkpointIteration`, "must precede stopping");
  if (island === undefined || completedIterations === undefined || archiveSize === undefined || checkpointIteration === undefined || checkpointValidationBits === undefined || !stopReason) return undefined;
  return { island, completedIterations, stopReason, archiveSize, checkpointIteration, checkpointValidationBits };
};

const parseWindow = (value: unknown, path: string, errors: string[]): BachWindowResult | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a duration window");
  exactKeys(value, ["percent", "forwardDuration", "totalDuration", "relationFingerprint", "relationRows", "islandSeeds", "observationMeasure", "comparisonWarning", "wallClockMicros", "wallClockSeconds", "rounds", "islands", "published"], path, errors);
  const percentRaw = parsePositiveInteger(value.percent, `${path}.percent`, errors);
  const percent = WINDOW_PERCENTS.includes(percentRaw as BachWindowPercent) ? percentRaw as BachWindowPercent : undefined;
  if (!percent) addError(errors, `${path}.percent`, "expected 50, 100, or 150");
  const forwardDuration = parseRational(value.forwardDuration, `${path}.forwardDuration`, errors);
  const totalDuration = parseRational(value.totalDuration, `${path}.totalDuration`, errors);
  const relationFingerprint = parseString(value.relationFingerprint, `${path}.relationFingerprint`, errors);
  const relationRows = parsePositiveInteger(value.relationRows, `${path}.relationRows`, errors);
  const wallClockMicros = parsePositiveInteger(value.wallClockMicros, `${path}.wallClockMicros`, errors);
  const wallClockSeconds = finiteNonNegative(value.wallClockSeconds, `${path}.wallClockSeconds`, errors);
  if (!Array.isArray(value.rounds) || value.rounds.length === 0) addError(errors, `${path}.rounds`, "expected non-empty generation timings");
  else value.rounds.forEach((round, index) => parseRound(round, index, `${path}.rounds[${index}]`, errors));
  if (!Array.isArray(value.islands) || value.islands.length !== 8) addError(errors, `${path}.islands`, "expected eight islands");
  if (!Array.isArray(value.published) || value.published.length !== 4) addError(errors, `${path}.published`, "expected four validation-selected candidates");
  if (!percent || !forwardDuration || !totalDuration || !relationFingerprint || relationRows === undefined || wallClockMicros === undefined || wallClockSeconds === undefined || !Array.isArray(value.rounds) || !Array.isArray(value.islands) || !Array.isArray(value.published)) return undefined;
  if (relationRows !== EXPECTED_ROWS[percent]) addError(errors, `${path}.relationRows`, `must equal ${EXPECTED_ROWS[percent]}`);
  const expectedFingerprint = `bach-bwv772-fullsource-grid16-context2-pc-t12-v1:window${percent}:input76:output38:rows${EXPECTED_ROWS[percent]}`;
  if (relationFingerprint !== expectedFingerprint) addError(errors, `${path}.relationFingerprint`, "does not match the checked window architecture");
  const expectedSeeds = Array.from({ length: 8 }, (_, island) => 7001 + percent * 1009 + island * 7919);
  if (!Array.isArray(value.islandSeeds) || value.islandSeeds.length !== 8 || value.islandSeeds.some((seed, index) => seed !== expectedSeeds[index])) {
    addError(errors, `${path}.islandSeeds`, "must equal the deterministic eight-island seed vector");
  }
  if (value.observationMeasure !== "exact 1/16 duration grid over complete source plus forward window; context-two; pitch-class T12") addError(errors, `${path}.observationMeasure`, "unexpected observation measure");
  if (value.comparisonWarning !== "raw epiplexity is not compared across window lengths because row counts differ") addError(errors, `${path}.comparisonWarning`, "cross-window comparison contract changed");
  if (Math.abs(totalDuration.value - EXPECTED_TOTALS[percent]) > 1e-9) addError(errors, `${path}.totalDuration`, `must equal ${EXPECTED_TOTALS[percent]}`);
  if (Math.abs(forwardDuration.value - (EXPECTED_TOTALS[percent] - 2)) > 1e-9) addError(errors, `${path}.forwardDuration`, "must equal total duration minus the source duration");
  if (Math.abs(wallClockMicros / 1_000_000 - wallClockSeconds) > 0.01) addError(errors, path, "wall-clock units disagree");
  const islands = value.islands.map((island, index) => parseIsland(island, `${path}.islands[${index}]`, errors));
  const published = value.published.map((candidate, index) => parsePublished(candidate, percent, EXPECTED_TOTALS[percent], `${path}.published[${index}]`, errors));
  if (islands.some((island) => island === undefined) || published.some((candidate) => candidate === undefined)) return undefined;
  const checkedIslands = islands as BachIslandSummary[];
  const checkedPublished = published as BachPublishedCandidate[];
  if (new Set(checkedIslands.map((island) => island.island)).size !== 8) addError(errors, `${path}.islands`, "island identities must be exactly unique");
  if (new Set(checkedPublished.map((candidate) => candidate.candidateId)).size !== 4) addError(errors, `${path}.published`, "candidate identities must be unique");
  if (new Set(checkedPublished.map((candidate) => candidate.island)).size !== 4) addError(errors, `${path}.published`, "published candidates must come from distinct islands");
  return { percent, forwardDuration, totalDuration, relationFingerprint, relationRows, wallClockMicros, wallClockSeconds, rounds: value.rounds.length, islands: checkedIslands, published: checkedPublished };
};

const parseProvenance = (value: unknown, path: string, errors: string[]): void => {
  if (!isRecord(value)) {
    addError(errors, path, "expected provenance metadata");
    return;
  }
  exactKeys(value, ["sourceRevision", "trackedSourceTreeCleanAtStart", "backend", "guidanceObserverFingerprint", "validationObserverFingerprint", "sealedTestObserverFingerprint"], path, errors);
  if (value.sourceRevision !== EXPECTED_SOURCE_REVISION) addError(errors, `${path}.sourceRevision`, "does not match the attested generator revision");
  if (value.trackedSourceTreeCleanAtStart !== true) addError(errors, `${path}.trackedSourceTreeCleanAtStart`, "artifact was not generated from a clean tracked tree");
  if (value.backend !== "PyTorch CPU Float64 persistent protocol-v1 worker") addError(errors, `${path}.backend`, "unexpected numerical backend");
  if (value.guidanceObserverFingerprint !== GUIDANCE_FINGERPRINT) addError(errors, `${path}.guidanceObserverFingerprint`, "unexpected guidance observer");
  if (value.validationObserverFingerprint !== VALIDATION_FINGERPRINT) addError(errors, `${path}.validationObserverFingerprint`, "unexpected validation observer");
  if (value.sealedTestObserverFingerprint !== TEST_FINGERPRINT) addError(errors, `${path}.sealedTestObserverFingerprint`, "unexpected sealed-test observer");
};

const parseSearch = (value: unknown, path: string, errors: string[]): void => {
  if (!isRecord(value)) {
    addError(errors, path, "expected search configuration");
    return;
  }
  exactKeys(value, ["annealing", "antitheticSampling", "eliteCountPerIsland", "initialSigma", "islandSeedFormula", "islandsPerWindow", "logicalPopulationPerGeneration", "maximumIterations", "minimumIterations", "minimumSigma", "patience", "populationPerIsland", "protocolChunkSize", "publishedValidationSelectedPerWindow", "selectionPolicy", "smoothing", "usageMaskedUpdates"], path, errors);
  const expected: Readonly<Record<string, unknown>> = {
    annealing: 0.97,
    antitheticSampling: true,
    eliteCountPerIsland: 32,
    initialSigma: 2,
    islandSeedFormula: "7001 + windowPercent * 1009 + island * 7919",
    islandsPerWindow: 8,
    logicalPopulationPerGeneration: 2048,
    maximumIterations: 30,
    minimumIterations: 5,
    minimumSigma: 0.15,
    patience: 4,
    populationPerIsland: 256,
    protocolChunkSize: 32,
    publishedValidationSelectedPerWindow: 4,
    selectionPolicy: "guidance updates; validation checkpoints and stopping; sealed test after selection only",
    smoothing: 0.45,
    usageMaskedUpdates: true,
  };
  Object.entries(expected).forEach(([key, expectedValue]) => {
    if (value[key] !== expectedValue) addError(errors, `${path}.${key}`, `expected ${String(expectedValue)}`);
  });
};

const rationalEqual = (left: ExactRational, right: ExactRational): boolean =>
  left.numerator === right.numerator && left.denominator === right.denominator;

const prefixMatchesSource = (source: BachCheckedScore, candidate: BachCheckedScore): boolean => {
  if (source.voices.length !== candidate.voices.length) return false;
  return source.voices.every((sourceVoice) => {
    const candidateVoice = candidate.voices.find((voice) => voice.voice === sourceVoice.voice);
    if (!candidateVoice) return false;
    const prefix = candidateVoice.spans.filter((span) => span.onset.value < source.end.value);
    if (prefix.length !== sourceVoice.spans.length) return false;
    return prefix.every((span, index) => {
      const expected = sourceVoice.spans[index];
      if (!expected || !rationalEqual(span.onset, expected.onset) || !rationalEqual(span.duration, expected.duration) || span.cell.kind !== expected.cell.kind) return false;
      if (span.cell.kind === "rest" || expected.cell.kind === "rest") return span.cell.kind === expected.cell.kind;
      return span.cell.pitch === expected.cell.pitch && rationalEqual(span.cell.loudness, expected.cell.loudness);
    });
  });
};

export const parseBachDurationWindowCorpus = (value: unknown): BachDurationCorpusParseResult => {
  const errors: string[] = [];
  if (!isRecord(value)) return { ok: false, errors: ["$: expected a corpus object"] };
  exactKeys(value, ["experiment", "provenance", "source", "sourceDuration", "search", "windows"], "$", errors);
  if (value.experiment !== "bach-bwv772-duration-window-island-cem-v1") addError(errors, "$.experiment", "unexpected experiment identifier");
  parseProvenance(value.provenance, "$.provenance", errors);
  parseSearch(value.search, "$.search", errors);
  const source = parseBachCheckedScore(value.source, "$.source", errors);
  const sourceDuration = parseRational(value.sourceDuration, "$.sourceDuration", errors);
  if (!Array.isArray(value.windows) || value.windows.length !== 3) addError(errors, "$.windows", "expected exactly three duration windows");
  const windows = Array.isArray(value.windows)
    ? value.windows.map((window, index) => parseWindow(window, `$.windows[${index}]`, errors))
    : [];
  if (source && Math.abs(source.end.value - 2) > 1e-9) addError(errors, "$.source.end", "must equal the two-measure source extent 2");
  if (sourceDuration && Math.abs(sourceDuration.value - 2) > 1e-9) addError(errors, "$.sourceDuration", "must equal 2");
  if (!source || !sourceDuration || windows.some((window) => window === undefined)) return { ok: false, errors };
  const checkedWindows = windows as BachWindowResult[];
  if (checkedWindows.some((window, index) => window.percent !== WINDOW_PERCENTS[index])) addError(errors, "$.windows", "must be ordered 50%, 100%, 150%");
  checkedWindows.forEach((window, windowIndex) => window.published.forEach((candidate, candidateIndex) => {
    if (!prefixMatchesSource(source, candidate.score)) addError(errors, `$.windows[${windowIndex}].published[${candidateIndex}].score`, "source prefix must exactly equal the canonical top-level source");
  }));
  if (errors.length > 0) return { ok: false, errors };
  return {
    ok: true,
    value: {
      experiment: "bach-bwv772-duration-window-island-cem-v1",
      source,
      sourceDuration,
      islandsPerWindow: 8,
      populationPerIsland: 256,
      windows: checkedWindows,
    },
  };
};

export const parsedBachDurationWindowCorpus = parseBachDurationWindowCorpus(rawCorpus as unknown);
