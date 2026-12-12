import rawConditioned from "../generated/bachPrefixConditionedPilot.json";
import rawTriObjective from "../generated/bachTriObjectivePilot.json";
import {
  parseBachCheckedScore,
  type BachCheckedScore,
} from "./bachDurationWindowCemData";
import {
  addError,
  isRecord,
  parseFiniteNumber,
  parseNonNegativeInteger,
  parsePositiveInteger,
  parseString,
} from "./boundaryParsing";

export type FullScoreEstimate = Readonly<{
  meanLearnableBits: number;
  stdLearnableBits: number;
  meanResidualSquare: number;
}>;

export type PrefixTransferEstimate = Readonly<{
  meanHeldOutResidualSquare: number;
  meanAdaptedResidualSquare: number;
  meanConditionalUpdateBits: number;
}>;

export type ConditionedRoleEstimate = Readonly<{
  fullScore: FullScoreEstimate;
  prefixTransfer: PrefixTransferEstimate;
  standardizedFullEpiplexity: number;
  transferPenalty: number;
  utility: number;
}>;

export type ConditionedCandidate = Readonly<{
  candidateId: string;
  island: number;
  iteration: number;
  generatedOnsetEvents: number;
  score: BachCheckedScore;
  guidance: ConditionedRoleEstimate;
  validation: ConditionedRoleEstimate;
  reporting: ConditionedRoleEstimate;
}>;

export type ConditionedPilot = Readonly<{
  experiment: "bach-bwv772-prefix-conditioned-cem-pilot-v1";
  percent: 50;
  relationRows: 552;
  wallClockSeconds: number;
  candidates: readonly ConditionedCandidate[];
}>;

export type ParetoAxes = Readonly<{
  genericFullScoreEpiplexityBits: number;
  bachTrainedFullScoreEpiplexityBits: number;
  bachPrefixTransferResidual: number;
}>;

export type TriObjectiveRoleEstimate = Readonly<{
  genericFullScore: FullScoreEstimate;
  bachTrainedFullScore: FullScoreEstimate;
  bachPrefixTransfer: PrefixTransferEstimate;
  paretoAxes: ParetoAxes;
}>;

export type TriObjectiveCandidate = Readonly<{
  candidateId: string;
  island: number;
  iteration: number;
  generatedOnsetEvents: number;
  score: BachCheckedScore;
  validation: TriObjectiveRoleEstimate;
  reporting: TriObjectiveRoleEstimate;
}>;

export type TriObjectivePilot = Readonly<{
  experiment: "bach-bwv772-music21-three-axis-cem-pilot-50-v1";
  percent: 50;
  iterations: 8;
  populationPerIsland: 128;
  guidanceFrontierSize: 24;
  validationFrontierSize: 12;
  wallClockSeconds: number;
  candidates: readonly TriObjectiveCandidate[];
}>;

export type RecentBachParseResult =
  | Readonly<{ ok: true; conditioned: ConditionedPilot; triObjective: TriObjectivePilot }>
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

const parseFullScore = (value: unknown, path: string, errors: string[]): FullScoreEstimate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a full-score estimate");
  exactKeys(value, ["meanLearnableBits", "meanResidualSquare", "stdLearnableBits"], path, errors);
  const meanLearnableBits = nonNegativeFinite(value.meanLearnableBits, `${path}.meanLearnableBits`, errors);
  const meanResidualSquare = nonNegativeFinite(value.meanResidualSquare, `${path}.meanResidualSquare`, errors);
  const stdLearnableBits = nonNegativeFinite(value.stdLearnableBits, `${path}.stdLearnableBits`, errors);
  if (meanLearnableBits === undefined || meanResidualSquare === undefined || stdLearnableBits === undefined) return undefined;
  return { meanLearnableBits, meanResidualSquare, stdLearnableBits };
};

const parseTransfer = (value: unknown, path: string, errors: string[]): PrefixTransferEstimate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a prefix-transfer estimate");
  exactKeys(value, ["meanAdaptedResidualSquare", "meanConditionalUpdateBits", "meanHeldOutResidualSquare"], path, errors);
  const meanHeldOutResidualSquare = nonNegativeFinite(value.meanHeldOutResidualSquare, `${path}.meanHeldOutResidualSquare`, errors);
  const meanAdaptedResidualSquare = nonNegativeFinite(value.meanAdaptedResidualSquare, `${path}.meanAdaptedResidualSquare`, errors);
  const meanConditionalUpdateBits = nonNegativeFinite(value.meanConditionalUpdateBits, `${path}.meanConditionalUpdateBits`, errors);
  if (meanHeldOutResidualSquare === undefined || meanAdaptedResidualSquare === undefined || meanConditionalUpdateBits === undefined) return undefined;
  return { meanHeldOutResidualSquare, meanAdaptedResidualSquare, meanConditionalUpdateBits };
};

const parseTrace = (value: unknown, path: string, errors: string[], itemKind: "number" | "boolean"): void => {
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
      const valid = itemKind === "boolean" ? typeof item === "boolean" : typeof item === "number" && Number.isFinite(item);
      if (!valid) addError(errors, `${path}[${rowIndex}][${lane}]`, `expected a finite ${itemKind}`);
    });
  });
};

const parseConditionedRole = (value: unknown, path: string, errors: string[]): ConditionedRoleEstimate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a conditioned observer role");
  exactKeys(value, ["fullScore", "prefixTransfer", "standardizedFullEpiplexity", "transferPenalty", "utility"], path, errors);
  const fullScore = parseFullScore(value.fullScore, `${path}.fullScore`, errors);
  const prefixTransfer = parseTransfer(value.prefixTransfer, `${path}.prefixTransfer`, errors);
  const standardizedFullEpiplexity = parseFiniteNumber(value.standardizedFullEpiplexity, `${path}.standardizedFullEpiplexity`, errors);
  const transferPenalty = nonNegativeFinite(value.transferPenalty, `${path}.transferPenalty`, errors);
  const utility = parseFiniteNumber(value.utility, `${path}.utility`, errors);
  if (!fullScore || !prefixTransfer || standardizedFullEpiplexity === undefined || transferPenalty === undefined || utility === undefined) return undefined;
  return { fullScore, prefixTransfer, standardizedFullEpiplexity, transferPenalty, utility };
};

const parseConditionedCandidate = (value: unknown, path: string, errors: string[]): ConditionedCandidate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a conditioned candidate");
  exactKeys(value, ["candidateId", "generatedOnsetEvents", "guidance", "island", "iteration", "sample", "score", "sealedTest", "trace", "traceUsage", "validation"], path, errors);
  const candidateId = parseString(value.candidateId, `${path}.candidateId`, errors);
  const island = parseNonNegativeInteger(value.island, `${path}.island`, errors);
  const iteration = parseNonNegativeInteger(value.iteration, `${path}.iteration`, errors);
  const events = parsePositiveInteger(value.generatedOnsetEvents, `${path}.generatedOnsetEvents`, errors);
  const sample = parseNonNegativeInteger(value.sample, `${path}.sample`, errors);
  parseTrace(value.trace, `${path}.trace`, errors, "number");
  parseTrace(value.traceUsage, `${path}.traceUsage`, errors, "boolean");
  const score = parseBachCheckedScore(value.score, `${path}.score`, errors);
  const guidance = parseConditionedRole(value.guidance, `${path}.guidance`, errors);
  const validation = parseConditionedRole(value.validation, `${path}.validation`, errors);
  const reporting = parseConditionedRole(value.sealedTest, `${path}.sealedTest`, errors);
  if (island !== undefined && island > 3) addError(errors, `${path}.island`, "must lie in [0,3]");
  if (iteration !== undefined && iteration > 11) addError(errors, `${path}.iteration`, "must lie in [0,11]");
  if (sample !== undefined && sample > 127) addError(errors, `${path}.sample`, "must lie in [0,127]");
  if (events !== undefined && events > 16) addError(errors, `${path}.generatedOnsetEvents`, "must not exceed 16");
  if (candidateId && island !== undefined && iteration !== undefined && sample !== undefined && candidateId !== `bach-window-50-island-${island}-iteration-${iteration}-sample-${sample}`) addError(errors, `${path}.candidateId`, "does not match its typed search coordinates");
  if (score && Math.abs(score.end.value - 3) > 1e-9) addError(errors, `${path}.score.end`, "must equal three whole notes");
  if (!candidateId || island === undefined || iteration === undefined || events === undefined || !score || !guidance || !validation || !reporting) return undefined;
  return { candidateId, island, iteration, generatedOnsetEvents: events, score, guidance, validation, reporting };
};

const parseConditioned = (value: unknown, errors: string[]): ConditionedPilot | undefined => {
  const path = "conditioned";
  if (!isRecord(value)) return addError(errors, path, "expected an artifact object");
  exactKeys(value, ["experiment", "provenance", "search", "source", "sourceDuration", "windows"], path, errors);
  if (value.experiment !== "bach-bwv772-prefix-conditioned-cem-pilot-v1") addError(errors, `${path}.experiment`, "unexpected experiment identity");
  if (!isRecord(value.provenance)) addError(errors, `${path}.provenance`, "expected provenance");
  else {
    if (value.provenance.calibrationArtifactSha256 !== "09d546c80d2167795d0f718e345bce6a5eefa9e828a4994268d996f3d730bc7e") addError(errors, `${path}.provenance.calibrationArtifactSha256`, "unexpected calibration artifact");
    if (value.provenance.ensembleArtifactSha256 !== "f371c5eedc681d6cd250bdf096070c51394e1beeba3643e885bee33ff3c711da") addError(errors, `${path}.provenance.ensembleArtifactSha256`, "unexpected observer ensemble");
  }
  if (!isRecord(value.search)) addError(errors, `${path}.search`, "expected search contract");
  else {
    if (value.search.islandsPerWindow !== 4 || value.search.populationPerIsland !== 128 || value.search.maximumIterations !== 12 || value.search.logicalPopulationPerGeneration !== 512) addError(errors, `${path}.search`, "unexpected fixed pilot budget");
    if (value.search.conditionalUpdateBitsInObjective !== false) addError(errors, `${path}.search.conditionalUpdateBitsInObjective`, "must remain false");
    if (value.search.objective !== "fixed-cohort z(full epiplexity) - 0.25 * q05/q95-clamped zero-shot transfer penalty") addError(errors, `${path}.search.objective`, "unexpected frozen scalar objective");
    if (value.search.selectionPolicy !== "guidance utility updates; validation utility checkpoints and stopping; sealed test after selection only") addError(errors, `${path}.search.selectionPolicy`, "unexpected seed-role policy");
  }
  const source = parseBachCheckedScore(value.source, `${path}.source`, errors);
  if (source && Math.abs(source.end.value - 2) > 1e-9) addError(errors, `${path}.source.end`, "must equal two whole notes");
  if (!isRecord(value.sourceDuration) || value.sourceDuration.numerator !== "2" || value.sourceDuration.denominator !== "1" || value.sourceDuration.text !== "2/1") addError(errors, `${path}.sourceDuration`, "must be the canonical two-whole-note duration");
  if (!Array.isArray(value.windows) || value.windows.length !== 1 || !isRecord(value.windows[0])) return addError(errors, `${path}.windows`, "expected exactly one 50% window");
  const window = value.windows[0];
  if (window.percent !== 50 || window.relationRows !== 552) addError(errors, `${path}.windows[0]`, "unexpected 50% relation identity");
  if (window.relationFingerprint !== "bach-bwv772-fullsource-grid16-context2-pc-t12-v1:window50:input76:output38:rows552") addError(errors, `${path}.windows[0].relationFingerprint`, "unexpected checked relation fingerprint");
  if (window.observationMeasure !== "exact 1/16 duration grid over complete source plus forward window; context-two; pitch-class T12") addError(errors, `${path}.windows[0].observationMeasure`, "unexpected observation measure");
  if (!Array.isArray(window.rounds) || window.rounds.length !== 12 || !Array.isArray(window.islands) || window.islands.length !== 4) addError(errors, `${path}.windows[0]`, "unexpected completed pilot shape");
  const wallClockSeconds = nonNegativeFinite(window.wallClockSeconds, `${path}.windows[0].wallClockSeconds`, errors);
  if (!Array.isArray(window.published) || window.published.length !== 4) return addError(errors, `${path}.windows[0].published`, "expected four validation-selected candidates");
  const candidates = window.published.map((candidate, index) => parseConditionedCandidate(candidate, `${path}.windows[0].published[${index}]`, errors));
  if (candidates.some((candidate) => candidate === undefined) || wallClockSeconds === undefined) return undefined;
  const checked = candidates as ConditionedCandidate[];
  if (new Set(checked.map((candidate) => candidate.candidateId)).size !== 4) addError(errors, `${path}.windows[0].published`, "candidate identities must be unique");
  if (new Set(checked.map((candidate) => candidate.island)).size !== 4) addError(errors, `${path}.windows[0].published`, "each island must contribute once");
  return { experiment: "bach-bwv772-prefix-conditioned-cem-pilot-v1", percent: 50, relationRows: 552, wallClockSeconds, candidates: checked };
};

const parseParetoAxes = (value: unknown, path: string, errors: string[]): ParetoAxes | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected three raw Pareto axes");
  exactKeys(value, ["bachPrefixTransferResidual", "bachTrainedFullScoreEpiplexityBits", "genericFullScoreEpiplexityBits"], path, errors);
  const generic = nonNegativeFinite(value.genericFullScoreEpiplexityBits, `${path}.genericFullScoreEpiplexityBits`, errors);
  const bach = nonNegativeFinite(value.bachTrainedFullScoreEpiplexityBits, `${path}.bachTrainedFullScoreEpiplexityBits`, errors);
  const transfer = nonNegativeFinite(value.bachPrefixTransferResidual, `${path}.bachPrefixTransferResidual`, errors);
  if (generic === undefined || bach === undefined || transfer === undefined) return undefined;
  return { genericFullScoreEpiplexityBits: generic, bachTrainedFullScoreEpiplexityBits: bach, bachPrefixTransferResidual: transfer };
};

const parseTriRole = (value: unknown, path: string, errors: string[]): TriObjectiveRoleEstimate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a three-axis observer role");
  exactKeys(value, ["bachPrefixTransfer", "bachTrainedFullScore", "genericFullScore", "paretoAxes"], path, errors);
  const genericFullScore = parseFullScore(value.genericFullScore, `${path}.genericFullScore`, errors);
  const bachTrainedFullScore = parseFullScore(value.bachTrainedFullScore, `${path}.bachTrainedFullScore`, errors);
  const bachPrefixTransfer = parseTransfer(value.bachPrefixTransfer, `${path}.bachPrefixTransfer`, errors);
  const paretoAxes = parseParetoAxes(value.paretoAxes, `${path}.paretoAxes`, errors);
  if (!genericFullScore || !bachTrainedFullScore || !bachPrefixTransfer || !paretoAxes) return undefined;
  if (Math.abs(paretoAxes.genericFullScoreEpiplexityBits - genericFullScore.meanLearnableBits) > 1e-12) addError(errors, `${path}.paretoAxes`, "generic axis disagrees with its estimate");
  if (Math.abs(paretoAxes.bachTrainedFullScoreEpiplexityBits - bachTrainedFullScore.meanLearnableBits) > 1e-12) addError(errors, `${path}.paretoAxes`, "Bach-trained axis disagrees with its estimate");
  if (Math.abs(paretoAxes.bachPrefixTransferResidual - bachPrefixTransfer.meanHeldOutResidualSquare) > 1e-12) addError(errors, `${path}.paretoAxes`, "transfer axis disagrees with its estimate");
  return { genericFullScore, bachTrainedFullScore, bachPrefixTransfer, paretoAxes };
};

const parseTriCandidate = (value: unknown, path: string, errors: string[]): TriObjectiveCandidate | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a three-axis candidate");
  exactKeys(value, ["candidateId", "generatedOnsetEvents", "island", "iteration", "reporting", "sample", "score", "trace", "traceUsage", "validation"], path, errors);
  const candidateId = parseString(value.candidateId, `${path}.candidateId`, errors);
  const island = parseNonNegativeInteger(value.island, `${path}.island`, errors);
  const iteration = parseNonNegativeInteger(value.iteration, `${path}.iteration`, errors);
  const events = parsePositiveInteger(value.generatedOnsetEvents, `${path}.generatedOnsetEvents`, errors);
  const sample = parseNonNegativeInteger(value.sample, `${path}.sample`, errors);
  parseTrace(value.trace, `${path}.trace`, errors, "number");
  parseTrace(value.traceUsage, `${path}.traceUsage`, errors, "boolean");
  const score = parseBachCheckedScore(value.score, `${path}.score`, errors);
  const validation = parseTriRole(value.validation, `${path}.validation`, errors);
  const reporting = parseTriRole(value.reporting, `${path}.reporting`, errors);
  if (island !== undefined && island > 6) addError(errors, `${path}.island`, "must lie in [0,6]");
  if (iteration !== undefined && iteration > 7) addError(errors, `${path}.iteration`, "must lie in [0,7]");
  if (sample !== undefined && sample > 127) addError(errors, `${path}.sample`, "must lie in [0,127]");
  if (events !== undefined && events > 16) addError(errors, `${path}.generatedOnsetEvents`, "must not exceed 16");
  if (candidateId && island !== undefined && iteration !== undefined && sample !== undefined && candidateId !== `tri50-island-${island}-iteration-${iteration}-sample-${sample}`) addError(errors, `${path}.candidateId`, "does not match its typed search coordinates");
  if (score && Math.abs(score.end.value - 3) > 1e-9) addError(errors, `${path}.score.end`, "must equal three whole notes");
  if (!candidateId || island === undefined || iteration === undefined || events === undefined || !score || !validation || !reporting) return undefined;
  return { candidateId, island, iteration, generatedOnsetEvents: events, score, validation, reporting };
};

const parseTriObjective = (value: unknown, errors: string[]): TriObjectivePilot | undefined => {
  const path = "triObjective";
  if (!isRecord(value)) return addError(errors, path, "expected an artifact object");
  exactKeys(value, ["directions", "eliteCount", "experiment", "fixedIterations", "guidanceFrontierSize", "islands", "policy", "populationPerIsland", "provenance", "publishedValidationFrontier", "reportingActualBachReference", "rounds", "validationActualBachReference", "validationFrontierSize", "wallClockMicros", "windowPercent"], path, errors);
  if (value.experiment !== "bach-bwv772-music21-three-axis-cem-pilot-50-v1") addError(errors, `${path}.experiment`, "unexpected experiment identity");
  if (value.windowPercent !== 50 || value.fixedIterations !== 8 || value.populationPerIsland !== 128 || value.eliteCount !== 16) addError(errors, path, "unexpected fixed pilot budget");
  if (value.guidanceFrontierSize !== 24 || value.validationFrontierSize !== 12) addError(errors, path, "unexpected published frontier sizes");
  const expectedDirections = ["generic", "bach", "transfer", "generic-bach", "generic-transfer", "bach-transfer", "balanced"];
  if (!Array.isArray(value.directions) || value.directions.length !== 7 || value.directions.some((direction, index) => !isRecord(direction) || direction.label !== expectedDirections[index])) addError(errors, `${path}.directions`, "expected the seven fixed decomposition directions");
  if (!Array.isArray(value.islands) || value.islands.length !== 7 || value.islands.some((island, index) => !isRecord(island) || island.island !== index || island.direction !== expectedDirections[index] || island.completedIterations !== 8 || island.seed !== 77021 + index * 1009)) addError(errors, `${path}.islands`, "expected seven typed decomposition islands with fixed seeds");
  if (!Array.isArray(value.rounds) || value.rounds.length !== 8) addError(errors, `${path}.rounds`, "expected eight fixed rounds");
  if (!isRecord(value.policy)) addError(errors, `${path}.policy`, "expected publication policy");
  else if (value.policy.scalarizationUsedForPublication !== false || value.policy.validationSelectsFinalParetoFrontier !== true || value.policy.reportingSeedsDoNotSelect !== true) {
    addError(errors, `${path}.policy`, "raw validation Pareto publication contract changed");
  }
  if (!isRecord(value.provenance)) addError(errors, `${path}.provenance`, "expected provenance");
  else {
    if (value.provenance.auditArtifactSha256 !== "89575732f8d15c32590eb846188855b072bf3d9d503bbd93b6088039ec4372e4") addError(errors, `${path}.provenance.auditArtifactSha256`, "unexpected audit artifact");
    if (value.provenance.ensembleArtifactSha256 !== "48afd7003272af9d1464cd8a37bca7fac724b63db37748602753a83c5e4f99a6") addError(errors, `${path}.provenance.ensembleArtifactSha256`, "unexpected Music21 ensemble");
  }
  const wallClockMicros = parsePositiveInteger(value.wallClockMicros, `${path}.wallClockMicros`, errors);
  if (!Array.isArray(value.publishedValidationFrontier) || value.publishedValidationFrontier.length !== 12) return addError(errors, `${path}.publishedValidationFrontier`, "expected the complete 12-candidate validation frontier");
  const candidates = value.publishedValidationFrontier.map((candidate, index) => parseTriCandidate(candidate, `${path}.publishedValidationFrontier[${index}]`, errors));
  if (candidates.some((candidate) => candidate === undefined) || wallClockMicros === undefined) return undefined;
  const checked = candidates as TriObjectiveCandidate[];
  if (new Set(checked.map((candidate) => candidate.candidateId)).size !== 12) addError(errors, `${path}.publishedValidationFrontier`, "candidate identities must be unique");
  return {
    experiment: "bach-bwv772-music21-three-axis-cem-pilot-50-v1",
    percent: 50,
    iterations: 8,
    populationPerIsland: 128,
    guidanceFrontierSize: 24,
    validationFrontierSize: 12,
    wallClockSeconds: wallClockMicros / 1_000_000,
    candidates: checked,
  };
};

export const dominates = (left: ParetoAxes, right: ParetoAxes): boolean => {
  const noWorse = left.genericFullScoreEpiplexityBits >= right.genericFullScoreEpiplexityBits
    && left.bachTrainedFullScoreEpiplexityBits >= right.bachTrainedFullScoreEpiplexityBits
    && left.bachPrefixTransferResidual <= right.bachPrefixTransferResidual;
  const strictlyBetter = left.genericFullScoreEpiplexityBits > right.genericFullScoreEpiplexityBits
    || left.bachTrainedFullScoreEpiplexityBits > right.bachTrainedFullScoreEpiplexityBits
    || left.bachPrefixTransferResidual < right.bachPrefixTransferResidual;
  return noWorse && strictlyBetter;
};

export const reportingNondominatedIds = (candidates: readonly TriObjectiveCandidate[]): ReadonlySet<string> => new Set(
  candidates
    .filter((candidate) => !candidates.some((other) => other.candidateId !== candidate.candidateId && dominates(other.reporting.paretoAxes, candidate.reporting.paretoAxes)))
    .map((candidate) => candidate.candidateId),
);

export const parseRecentBachGenerations = (
  conditionedRaw: unknown = rawConditioned,
  triObjectiveRaw: unknown = rawTriObjective,
): RecentBachParseResult => {
  const errors: string[] = [];
  const conditioned = parseConditioned(conditionedRaw, errors);
  const triObjective = parseTriObjective(triObjectiveRaw, errors);
  if (!conditioned || !triObjective || errors.length > 0) return { ok: false, errors };
  const robust = reportingNondominatedIds(triObjective.candidates);
  if (robust.size !== 7) {
    return { ok: false, errors: [`triObjective.publishedValidationFrontier: expected seven reporting-nondominated candidates, found ${robust.size}`] };
  }
  return { ok: true, conditioned, triObjective };
};

export const parsedRecentBachGenerations = parseRecentBachGenerations();
