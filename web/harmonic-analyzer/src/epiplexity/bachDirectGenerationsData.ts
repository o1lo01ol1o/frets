import rawDirect from "../generated/bachDirectEpiplexityPilot.json";
import { parseBachCheckedScore, type BachCheckedScore } from "./bachDurationWindowCemData";
import {
  addError,
  isRecord,
  parseFiniteNumber,
  parseNonNegativeInteger,
  parsePositiveInteger,
  parseString,
} from "./boundaryParsing";

export type DirectFullScoreEstimate = Readonly<{
  meanLearnableBits: number;
  stdLearnableBits: number;
  meanResidualSquare: number;
}>;

export type DirectTransferEstimate = Readonly<{
  meanHeldOutResidualSquare: number;
  meanAdaptedResidualSquare: number;
  meanConditionalUpdateBits: number;
}>;

export type DirectParetoAxes = Readonly<{
  genericFullScoreEpiplexityBits: number;
  directCnnFullScoreEpiplexityBits: number;
  predictiveObserverPrefixTransferResidual: number;
}>;

export type DirectRoleEstimate = Readonly<{
  genericFullScore: DirectFullScoreEstimate;
  directCnnFullScore: DirectFullScoreEstimate;
  predictiveObserverPrefixTransfer: DirectTransferEstimate;
  paretoAxes: DirectParetoAxes;
}>;

export type DirectGenerationCandidate = Readonly<{
  candidateId: string;
  island: number;
  iteration: number;
  sample: number;
  generatedOnsetEvents: number;
  temporalLength: 46;
  temporalRelationSha256: string;
  score: BachCheckedScore;
  validation: DirectRoleEstimate;
  reporting: DirectRoleEstimate;
}>;

export type DirectGenerationPilot = Readonly<{
  experiment: "bach-bwv772-direct-epiplexity-three-axis-cem-pilot-50-v1";
  wallClockSeconds: number;
  guidanceFrontierSize: 54;
  validationFrontierSize: 23;
  candidates: readonly DirectGenerationCandidate[];
}>;

export type DirectGenerationParseResult =
  | Readonly<{ ok: true; value: DirectGenerationPilot }>
  | Readonly<{ ok: false; errors: readonly string[] }>;

const exactKeys = (value: Record<string, unknown>, expected: readonly string[], path: string, errors: string[]): void => {
  const actual = Object.keys(value).sort();
  const canonical = [...expected].sort();
  if (actual.length !== canonical.length || actual.some((key, index) => key !== canonical[index])) {
    addError(errors, path, `expected exactly the keys ${canonical.join(", ")}`);
  }
};

const nonNegativeFinite = (value: unknown, path: string, errors: string[]): number | undefined => {
  const parsed = parseFiniteNumber(value, path, errors);
  if (parsed === undefined) return undefined;
  return parsed >= 0 ? parsed : addError(errors, path, "expected a non-negative finite number");
};

const parseFullScore = (value: unknown, path: string, errors: string[]): DirectFullScoreEstimate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a full-score estimate");
  exactKeys(value, ["meanLearnableBits", "meanResidualSquare", "stdLearnableBits"], path, errors);
  const meanLearnableBits = nonNegativeFinite(value.meanLearnableBits, `${path}.meanLearnableBits`, errors);
  const meanResidualSquare = nonNegativeFinite(value.meanResidualSquare, `${path}.meanResidualSquare`, errors);
  const stdLearnableBits = nonNegativeFinite(value.stdLearnableBits, `${path}.stdLearnableBits`, errors);
  if (meanLearnableBits === undefined || meanResidualSquare === undefined || stdLearnableBits === undefined) return undefined;
  return { meanLearnableBits, meanResidualSquare, stdLearnableBits };
};

const parseTransfer = (value: unknown, path: string, errors: string[]): DirectTransferEstimate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a prefix-transfer estimate");
  exactKeys(value, ["meanAdaptedResidualSquare", "meanConditionalUpdateBits", "meanHeldOutResidualSquare"], path, errors);
  const meanHeldOutResidualSquare = nonNegativeFinite(value.meanHeldOutResidualSquare, `${path}.meanHeldOutResidualSquare`, errors);
  const meanAdaptedResidualSquare = nonNegativeFinite(value.meanAdaptedResidualSquare, `${path}.meanAdaptedResidualSquare`, errors);
  const meanConditionalUpdateBits = nonNegativeFinite(value.meanConditionalUpdateBits, `${path}.meanConditionalUpdateBits`, errors);
  if (meanHeldOutResidualSquare === undefined || meanAdaptedResidualSquare === undefined || meanConditionalUpdateBits === undefined) return undefined;
  return { meanHeldOutResidualSquare, meanAdaptedResidualSquare, meanConditionalUpdateBits };
};

const parseAxes = (value: unknown, path: string, errors: string[]): DirectParetoAxes | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected three raw Pareto axes");
  exactKeys(value, ["directCnnFullScoreEpiplexityBits", "genericFullScoreEpiplexityBits", "predictiveObserverPrefixTransferResidual"], path, errors);
  const generic = nonNegativeFinite(value.genericFullScoreEpiplexityBits, `${path}.genericFullScoreEpiplexityBits`, errors);
  const direct = nonNegativeFinite(value.directCnnFullScoreEpiplexityBits, `${path}.directCnnFullScoreEpiplexityBits`, errors);
  const transfer = nonNegativeFinite(value.predictiveObserverPrefixTransferResidual, `${path}.predictiveObserverPrefixTransferResidual`, errors);
  if (generic === undefined || direct === undefined || transfer === undefined) return undefined;
  return { genericFullScoreEpiplexityBits: generic, directCnnFullScoreEpiplexityBits: direct, predictiveObserverPrefixTransferResidual: transfer };
};

const parseRole = (value: unknown, path: string, errors: string[]): DirectRoleEstimate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a direct-CNN observer role");
  exactKeys(value, ["directCnnFullScore", "genericFullScore", "paretoAxes", "predictiveObserverPrefixTransfer"], path, errors);
  const genericFullScore = parseFullScore(value.genericFullScore, `${path}.genericFullScore`, errors);
  const directCnnFullScore = parseFullScore(value.directCnnFullScore, `${path}.directCnnFullScore`, errors);
  const predictiveObserverPrefixTransfer = parseTransfer(value.predictiveObserverPrefixTransfer, `${path}.predictiveObserverPrefixTransfer`, errors);
  const paretoAxes = parseAxes(value.paretoAxes, `${path}.paretoAxes`, errors);
  if (!genericFullScore || !directCnnFullScore || !predictiveObserverPrefixTransfer || !paretoAxes) return undefined;
  if (Math.abs(genericFullScore.meanLearnableBits - paretoAxes.genericFullScoreEpiplexityBits) > 1e-12) addError(errors, `${path}.paretoAxes`, "generic axis disagrees with estimate");
  if (Math.abs(directCnnFullScore.meanLearnableBits - paretoAxes.directCnnFullScoreEpiplexityBits) > 1e-12) addError(errors, `${path}.paretoAxes`, "direct axis disagrees with estimate");
  if (Math.abs(predictiveObserverPrefixTransfer.meanHeldOutResidualSquare - paretoAxes.predictiveObserverPrefixTransferResidual) > 1e-12) addError(errors, `${path}.paretoAxes`, "transfer axis disagrees with estimate");
  return { genericFullScore, directCnnFullScore, predictiveObserverPrefixTransfer, paretoAxes };
};

const parseTrace = (value: unknown, path: string, errors: string[], itemType: "number" | "boolean"): void => {
  if (!Array.isArray(value) || value.length !== 16) {
    addError(errors, path, "expected exactly 16 typed onset-decision rows");
    return;
  }
  value.forEach((row, rowIndex) => {
    if (!Array.isArray(row) || row.length !== 6) {
      addError(errors, `${path}[${rowIndex}]`, "expected exactly six decision lanes");
      return;
    }
    row.forEach((item, lane) => {
      const valid = itemType === "boolean" ? typeof item === "boolean" : typeof item === "number" && Number.isFinite(item);
      if (!valid) addError(errors, `${path}[${rowIndex}][${lane}]`, `expected a finite ${itemType}`);
    });
  });
};

const parseCandidate = (value: unknown, path: string, errors: string[]): DirectGenerationCandidate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a direct-CNN generation candidate");
  exactKeys(value, ["candidateId", "generatedOnsetEvents", "island", "iteration", "reporting", "sample", "score", "temporalLength", "temporalRelationSha256", "trace", "traceUsage", "validation"], path, errors);
  const candidateId = parseString(value.candidateId, `${path}.candidateId`, errors);
  const island = parseNonNegativeInteger(value.island, `${path}.island`, errors);
  const iteration = parseNonNegativeInteger(value.iteration, `${path}.iteration`, errors);
  const sample = parseNonNegativeInteger(value.sample, `${path}.sample`, errors);
  const generatedOnsetEvents = parsePositiveInteger(value.generatedOnsetEvents, `${path}.generatedOnsetEvents`, errors);
  const temporalLength = parsePositiveInteger(value.temporalLength, `${path}.temporalLength`, errors);
  const temporalRelationSha256 = parseString(value.temporalRelationSha256, `${path}.temporalRelationSha256`, errors);
  parseTrace(value.trace, `${path}.trace`, errors, "number");
  parseTrace(value.traceUsage, `${path}.traceUsage`, errors, "boolean");
  const score = parseBachCheckedScore(value.score, `${path}.score`, errors);
  const validation = parseRole(value.validation, `${path}.validation`, errors);
  const reporting = parseRole(value.reporting, `${path}.reporting`, errors);
  if (island !== undefined && island > 6) addError(errors, `${path}.island`, "must lie in [0,6]");
  if (iteration !== undefined && iteration > 7) addError(errors, `${path}.iteration`, "must lie in [0,7]");
  if (sample !== undefined && sample > 127) addError(errors, `${path}.sample`, "must lie in [0,127]");
  if (generatedOnsetEvents !== undefined && generatedOnsetEvents > 16) addError(errors, `${path}.generatedOnsetEvents`, "must not exceed 16");
  if (temporalLength !== 46) addError(errors, `${path}.temporalLength`, "must equal the fixed 46-position temporal relation");
  if (temporalRelationSha256 && !/^[0-9a-f]{64}$/.test(temporalRelationSha256)) addError(errors, `${path}.temporalRelationSha256`, "must be lowercase SHA-256");
  if (candidateId && island !== undefined && iteration !== undefined && sample !== undefined && candidateId !== `direct50-island-${island}-iteration-${iteration}-sample-${sample}`) addError(errors, `${path}.candidateId`, "does not match typed search coordinates");
  if (score && Math.abs(score.end.value - 3) > 1e-9) addError(errors, `${path}.score.end`, "must equal three whole notes");
  if (!candidateId || island === undefined || iteration === undefined || sample === undefined || generatedOnsetEvents === undefined || temporalLength !== 46 || !temporalRelationSha256 || !score || !validation || !reporting) return undefined;
  return { candidateId, island, iteration, sample, generatedOnsetEvents, temporalLength: 46, temporalRelationSha256, score, validation, reporting };
};

export const directDominates = (left: DirectParetoAxes, right: DirectParetoAxes): boolean => {
  const noWorse = left.genericFullScoreEpiplexityBits >= right.genericFullScoreEpiplexityBits
    && left.directCnnFullScoreEpiplexityBits >= right.directCnnFullScoreEpiplexityBits
    && left.predictiveObserverPrefixTransferResidual <= right.predictiveObserverPrefixTransferResidual;
  const strict = left.genericFullScoreEpiplexityBits > right.genericFullScoreEpiplexityBits
    || left.directCnnFullScoreEpiplexityBits > right.directCnnFullScoreEpiplexityBits
    || left.predictiveObserverPrefixTransferResidual < right.predictiveObserverPrefixTransferResidual;
  return noWorse && strict;
};

export const directReportingNondominatedIds = (candidates: readonly DirectGenerationCandidate[]): ReadonlySet<string> => new Set(
  candidates
    .filter((candidate) => !candidates.some((other) => other.candidateId !== candidate.candidateId && directDominates(other.reporting.paretoAxes, candidate.reporting.paretoAxes)))
    .map((candidate) => candidate.candidateId),
);

export const parseDirectGenerations = (value: unknown = rawDirect): DirectGenerationParseResult => {
  const errors: string[] = [];
  const path = "direct";
  if (!isRecord(value)) return { ok: false, errors: ["direct: expected an artifact object"] };
  exactKeys(value, ["directions", "eliteCount", "experiment", "fixedIterations", "guidanceFrontierSize", "islands", "policy", "populationPerIsland", "provenance", "publishedValidationFrontier", "reportingActualBachReference", "rounds", "validationActualBachReference", "validationFrontierSize", "wallClockMicros", "windowPercent"], path, errors);
  if (value.experiment !== "bach-bwv772-direct-epiplexity-three-axis-cem-pilot-50-v1") addError(errors, `${path}.experiment`, "unexpected experiment identity");
  if (value.windowPercent !== 50 || value.fixedIterations !== 8 || value.populationPerIsland !== 128 || value.eliteCount !== 16) addError(errors, path, "unexpected fixed search budget");
  if (value.guidanceFrontierSize !== 54 || value.validationFrontierSize !== 23) addError(errors, path, "unexpected frontier cardinality");
  const labels = ["generic", "direct", "transfer", "generic-direct", "generic-transfer", "direct-transfer", "balanced"];
  if (!Array.isArray(value.directions) || value.directions.length !== 7 || value.directions.some((direction, index) => !isRecord(direction) || direction.label !== labels[index])) addError(errors, `${path}.directions`, "unexpected decomposition directions");
  if (!Array.isArray(value.islands) || value.islands.length !== 7 || value.islands.some((island, index) => !isRecord(island) || island.island !== index || island.direction !== labels[index] || island.seed !== 77021 + index * 1009 || island.completedIterations !== 8)) addError(errors, `${path}.islands`, "unexpected typed island identities");
  if (!Array.isArray(value.rounds) || value.rounds.length !== 8) addError(errors, `${path}.rounds`, "expected eight completed rounds");
  if (!isRecord(value.policy) || value.policy.scalarizationUsedForPublication !== false || value.policy.validationSelectsFinalParetoFrontier !== true || value.policy.reportingSeedsDoNotSelect !== true) addError(errors, `${path}.policy`, "raw Pareto publication contract changed");
  if (!isRecord(value.provenance)) addError(errors, `${path}.provenance`, "expected provenance");
  else {
    if (value.provenance.directEnsembleArtifactSha256 !== "66056926f0f9fb6698e759050f4aa1e5df440de5820b4787011f141d611f7122") addError(errors, `${path}.provenance.directEnsembleArtifactSha256`, "unexpected direct ensemble");
    if (value.provenance.directWeightsSha256 !== "5e43c65677c7101272265f15fac344dd86e9951fbd1b5028d67dffaba71a8fa7") addError(errors, `${path}.provenance.directWeightsSha256`, "unexpected direct weights");
    if (value.provenance.predictiveEnsembleArtifactSha256 !== "48afd7003272af9d1464cd8a37bca7fac724b63db37748602753a83c5e4f99a6") addError(errors, `${path}.provenance.predictiveEnsembleArtifactSha256`, "unexpected predictive ensemble");
    if (value.provenance.directAuditArtifactSha256 !== "f674ee6f38a518a3a65f3b4ad73a3fc196dd061fa78b45c9f750ad139693d9de") addError(errors, `${path}.provenance.directAuditArtifactSha256`, "unexpected direct audit");
  }
  const wallClockMicros = parsePositiveInteger(value.wallClockMicros, `${path}.wallClockMicros`, errors);
  if (!Array.isArray(value.publishedValidationFrontier) || value.publishedValidationFrontier.length !== 23) addError(errors, `${path}.publishedValidationFrontier`, "expected complete 23-candidate validation frontier");
  const candidates = Array.isArray(value.publishedValidationFrontier)
    ? value.publishedValidationFrontier.map((candidate, index) => parseCandidate(candidate, `${path}.publishedValidationFrontier[${index}]`, errors))
    : [];
  if (candidates.some((candidate) => candidate === undefined) || wallClockMicros === undefined || errors.length > 0) return { ok: false, errors };
  const checked = candidates as DirectGenerationCandidate[];
  if (new Set(checked.map((candidate) => candidate.candidateId)).size !== 23) return { ok: false, errors: ["direct.publishedValidationFrontier: candidate identities are not unique"] };
  const robust = directReportingNondominatedIds(checked);
  if (robust.size !== 9) return { ok: false, errors: [`direct.publishedValidationFrontier: expected nine reporting-nondominated candidates, found ${robust.size}`] };
  return {
    ok: true,
    value: {
      experiment: "bach-bwv772-direct-epiplexity-three-axis-cem-pilot-50-v1",
      wallClockSeconds: wallClockMicros / 1_000_000,
      guidanceFrontierSize: 54,
      validationFrontierSize: 23,
      candidates: checked,
    },
  };
};

export const parsedDirectGenerations = parseDirectGenerations();
