import {
  addError,
  isRecord,
  parseEnum,
  parseFiniteNumber,
  parseNonNegativeInteger,
  parsePositiveInteger,
  parseRational,
  parseString,
  type ExactRational,
} from "./boundaryParsing";
import {
  allDefined,
  parseAnalyzedChord,
  parseFit,
  parseVoiceList,
  samePitchMultiset,
  sameVoiceFrame,
  type AnalyzedHarmonyChord,
  type HarmonyFitEvidence,
  type HarmonyProbeAnswer,
  type HarmonyVoice,
  type KeyContext,
} from "./harmonyData";

const MODULATION_PROBES = [
  "pivot-count",
  "distinct-pivot-count",
  "signature-distance",
  "accidental-exposure",
  "chromatic-residual",
  "path-length",
  "first-source-degree",
  "first-target-degree",
  "second-source-degree",
  "second-target-degree",
  "function-change-count",
  "adjacent-common-tones",
  "minimum-adjacent-common-tones",
  "total-semitone-travel",
  "maximum-semitone-step",
  "inserted-voice-count",
  "removed-voice-count",
  "crossing-count",
  "voice-count-variation",
  "registered-range-span",
  "total-fit-cost",
] as const;

type ModulationProbeName = (typeof MODULATION_PROBES)[number];

export type PivotReading = Readonly<{
  label: string;
  sourceReading: AnalyzedHarmonyChord;
  targetReading: AnalyzedHarmonyChord;
}>;

export type ModulationProbeObservation = Readonly<{
  probe: ModulationProbeName;
  answer: HarmonyProbeAnswer;
}>;

export type ModulationBlendResult = Readonly<{
  id: string;
  ordinal: number;
  rank: number;
  percentile: number;
  reservoirScore: number;
  fitCost: ExactRational;
  strategy: "pivot";
  firstPivot: PivotReading;
  secondPivot: PivotReading;
  frames: readonly [
    readonly HarmonyVoice[],
    readonly HarmonyVoice[],
    readonly HarmonyVoice[],
    readonly HarmonyVoice[],
  ];
  fits: readonly [HarmonyFitEvidence, HarmonyFitEvidence, HarmonyFitEvidence];
  probes: readonly ModulationProbeObservation[];
}>;

export type ModulationBlendResults = readonly [
  ModulationBlendResult,
  ModulationBlendResult,
  ModulationBlendResult,
  ModulationBlendResult,
  ModulationBlendResult,
  ModulationBlendResult,
  ModulationBlendResult,
  ModulationBlendResult,
];

export type ModulationBlendSearch = Readonly<{
  id: string;
  title: string;
  description: string;
  bpm: number;
  source: AnalyzedHarmonyChord;
  target: AnalyzedHarmonyChord;
  candidatePoolSize: number;
  frontierSize: number;
  results: ModulationBlendResults;
}>;

export type ModulationCorpus = Readonly<{
  schemaVersion: 1;
  domain: "pivot-modulation";
  searches: readonly [ModulationBlendSearch];
}>;

export type ModulationCorpusParseResult =
  | Readonly<{ status: "ready"; corpus: ModulationCorpus }>
  | Readonly<{ status: "error"; errors: readonly string[] }>;

const keyFingerprint = (key: KeyContext): string =>
  `${key.tonic.letter}:${key.tonic.accidental}:${key.mode}:${key.signature.fifths}`;

const parsePivot = (
  value: unknown,
  path: string,
  sourceKey: KeyContext,
  targetKey: KeyContext,
  errors: string[],
): PivotReading | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected checked pivot evidence");
  const label = parseString(value.label, `${path}.label`, errors);
  const sourceReading = parseAnalyzedChord(value.sourceReading, `${path}.sourceReading`, errors);
  const targetReading = parseAnalyzedChord(value.targetReading, `${path}.targetReading`, errors);
  if (!label || !sourceReading || !targetReading) return undefined;
  if (keyFingerprint(sourceReading.key) !== keyFingerprint(sourceKey)) {
    addError(errors, `${path}.sourceReading.key`, "must equal the modulation source context");
    return undefined;
  }
  if (keyFingerprint(targetReading.key) !== keyFingerprint(targetKey)) {
    addError(errors, `${path}.targetReading.key`, "must equal the modulation target context");
    return undefined;
  }
  if (!sameVoiceFrame(sourceReading.voices, targetReading.voices)) {
    addError(errors, path, "both functional readings must share one exact registered voicing");
    return undefined;
  }
  return { label, sourceReading, targetReading };
};

const parseProbe = (
  value: unknown,
  path: string,
  errors: string[],
): ModulationProbeObservation | undefined => {
  if (!isRecord(value) || !isRecord(value.answer)) {
    return addError(errors, path, "expected a modulation probe observation");
  }
  const probe = parseEnum(value.probe, MODULATION_PROBES, `${path}.probe`, errors);
  const kind = parseEnum(
    value.answer.kind,
    ["count", "magnitude"] as const,
    `${path}.answer.kind`,
    errors,
  );
  if (probe === undefined || kind === undefined) return undefined;
  if (kind === "count") {
    const count = parseNonNegativeInteger(value.answer.value, `${path}.answer.value`, errors);
    return count === undefined ? undefined : { probe, answer: { kind, value: count } };
  }
  const magnitude = parseRational(value.answer.value, `${path}.answer.value`, errors);
  return magnitude === undefined ? undefined : { probe, answer: { kind, value: magnitude } };
};

const voiceExists = (voice: HarmonyVoice, frame: readonly HarmonyVoice[]): boolean =>
  frame.some((candidate) => candidate.id === voice.id && candidate.midi === voice.midi);

const fitMatchesEndpoints = (
  fit: HarmonyFitEvidence,
  source: readonly HarmonyVoice[],
  target: readonly HarmonyVoice[],
): boolean =>
  fit.matches.every(
    (match) => voiceExists(match.source, source) && voiceExists(match.target, target),
  ) &&
  fit.removed.every((voice) => voiceExists(voice, source)) &&
  fit.inserted.every((inserted) => voiceExists(inserted.target, target));

const parseResult = (
  value: unknown,
  path: string,
  searchId: string,
  source: AnalyzedHarmonyChord,
  target: AnalyzedHarmonyChord,
  errors: string[],
): ModulationBlendResult | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a modulation result");
  const id = parseString(value.id, `${path}.id`, errors);
  const ordinal = parsePositiveInteger(value.ordinal, `${path}.ordinal`, errors);
  const rank = parsePositiveInteger(value.rank, `${path}.rank`, errors);
  const percentile = parseFiniteNumber(value.percentile, `${path}.percentile`, errors);
  const reservoirScore = parseFiniteNumber(value.reservoirScore, `${path}.reservoirScore`, errors);
  const fitCost = parseRational(value.fitCost, `${path}.fitCost`, errors);
  const strategy = parseEnum(value.strategy, ["pivot"] as const, `${path}.strategy`, errors);
  const firstPivot = parsePivot(value.firstPivot, `${path}.firstPivot`, source.key, target.key, errors);
  const secondPivot = parsePivot(value.secondPivot, `${path}.secondPivot`, source.key, target.key, errors);

  let frames: ModulationBlendResult["frames"] | undefined;
  if (!Array.isArray(value.frames) || value.frames.length !== 4) {
    addError(errors, `${path}.frames`, "expected source, two pivots, and target");
  } else {
    const parsed = value.frames.map((frame, index) =>
      parseVoiceList(frame, `${path}.frames[${index}]`, errors),
    );
    if (allDefined(parsed)) {
      frames = [parsed[0]!, parsed[1]!, parsed[2]!, parsed[3]!];
    }
  }

  let fits: ModulationBlendResult["fits"] | undefined;
  if (!Array.isArray(value.fits) || value.fits.length !== 3) {
    addError(errors, `${path}.fits`, "expected three adjacent voice-leading fits");
  } else {
    const parsed = value.fits.map((fit, index) => parseFit(fit, `${path}.fits[${index}]`, errors));
    if (allDefined(parsed)) fits = [parsed[0]!, parsed[1]!, parsed[2]!];
  }

  let probes: readonly ModulationProbeObservation[] | undefined;
  if (!Array.isArray(value.probes)) {
    addError(errors, `${path}.probes`, "expected a probe array");
  } else {
    const parsed = value.probes.map((entry, index) =>
      parseProbe(entry, `${path}.probes[${index}]`, errors),
    );
    if (allDefined(parsed)) {
      const names = parsed.map((probe) => probe.probe);
      if (
        names.length !== MODULATION_PROBES.length ||
        new Set(names).size !== MODULATION_PROBES.length ||
        !MODULATION_PROBES.every((probe) => names.includes(probe))
      ) {
        addError(errors, `${path}.probes`, "must contain every modulation probe exactly once");
      } else probes = parsed;
    }
  }

  if (percentile !== undefined && (percentile < 0 || percentile > 1)) {
    addError(errors, `${path}.percentile`, "must lie from 0 through 1");
  }
  if (reservoirScore !== undefined && reservoirScore < 0) {
    addError(errors, `${path}.reservoirScore`, "must be non-negative");
  }
  if (id && ordinal !== undefined && id !== `${searchId}-result-${ordinal}`) {
    addError(errors, `${path}.id`, "must agree with the search ID and ordinal");
  }
  if (frames) {
    if (!sameVoiceFrame(frames[0], source.voices) || !sameVoiceFrame(frames[3], target.voices)) {
      addError(errors, `${path}.frames`, "must preserve the checked search endpoints");
    }
    if (firstPivot && !sameVoiceFrame(frames[1], firstPivot.sourceReading.voices)) {
      addError(errors, `${path}.frames[1]`, "must equal the first pivot voicing");
    }
    if (secondPivot && !sameVoiceFrame(frames[2], secondPivot.sourceReading.voices)) {
      addError(errors, `${path}.frames[2]`, "must equal the second pivot voicing");
    }
    if (samePitchMultiset(frames[1], frames[2])) {
      addError(errors, `${path}.frames`, "interior pivot chords must be distinct");
    }
    if (fits && !fits.every((fit, index) => fitMatchesEndpoints(fit, frames![index]!, frames![index + 1]!))) {
      addError(errors, `${path}.fits`, "fit evidence must belong to adjacent sounding frames");
    }
  }

  return id && ordinal !== undefined && rank !== undefined && percentile !== undefined && reservoirScore !== undefined && fitCost && strategy && firstPivot && secondPivot && frames && fits && probes
    ? { id, ordinal, rank, percentile, reservoirScore, fitCost, strategy, firstPivot, secondPivot, frames, fits, probes }
    : undefined;
};

const parseSearch = (
  value: unknown,
  path: string,
  errors: string[],
): ModulationBlendSearch | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a modulation search");
  const id = parseString(value.id, `${path}.id`, errors);
  const title = parseString(value.title, `${path}.title`, errors);
  const description = parseString(value.description, `${path}.description`, errors);
  const bpm = parsePositiveInteger(value.bpm, `${path}.bpm`, errors);
  const source = parseAnalyzedChord(value.source, `${path}.source`, errors);
  const target = parseAnalyzedChord(value.target, `${path}.target`, errors);
  const candidatePoolSize = parsePositiveInteger(
    value.candidatePoolSize,
    `${path}.candidatePoolSize`,
    errors,
  );
  const frontierSize = parseNonNegativeInteger(value.frontierSize, `${path}.frontierSize`, errors);
  if (!id || !title || !description || bpm === undefined || !source || !target || candidatePoolSize === undefined || frontierSize === undefined) {
    return undefined;
  }
  if (keyFingerprint(source.key) === keyFingerprint(target.key)) {
    addError(errors, path, "source and target tonal contexts must differ");
  }
  if (source.analysis.degree !== "I" || target.analysis.degree !== "I") {
    addError(errors, path, "source and target endpoints must be tonic chords");
  }
  if (frontierSize > candidatePoolSize) {
    addError(errors, `${path}.frontierSize`, "cannot exceed candidate pool size");
  }
  if (!Array.isArray(value.results) || value.results.length !== 8) {
    return addError(errors, `${path}.results`, "expected exactly eight empirical strata");
  }
  const parsed = value.results.map((result, index) =>
    parseResult(result, `${path}.results[${index}]`, id, source, target, errors),
  );
  if (!allDefined(parsed)) return undefined;
  const ranks = parsed.map((result) => result.rank);
  const scores = parsed.map((result) => result.reservoirScore);
  if (!ranks.every((rank, index) => index === 0 || rank > ranks[index - 1]!)) {
    addError(errors, `${path}.results`, "ranks must increase strictly");
  }
  if (!scores.every((score, index) => index === 0 || score >= scores[index - 1]!)) {
    addError(errors, `${path}.results`, "reservoir scores must be nondecreasing");
  }
  parsed.forEach((result, index) => {
    const firstRank = Math.floor((index * candidatePoolSize) / 8) + 1;
    const lastRank = Math.floor(((index + 1) * candidatePoolSize) / 8);
    if (result.rank < firstRank || result.rank > lastRank) {
      addError(errors, `${path}.results[${index}].rank`, "does not occupy its empirical stratum");
    }
  });
  return { id, title, description, bpm, source, target, candidatePoolSize, frontierSize, results: parsed as unknown as ModulationBlendResults };
};

export const parseModulationCorpus = (raw: unknown): ModulationCorpusParseResult => {
  const errors: string[] = [];
  if (!isRecord(raw)) return { status: "error", errors: ["corpus: expected an object"] };
  const schemaVersion = parseNonNegativeInteger(raw.schemaVersion, "corpus.schemaVersion", errors);
  const domain = parseString(raw.domain, "corpus.domain", errors);
  if (schemaVersion !== 1) addError(errors, "corpus.schemaVersion", "expected schema version 1");
  if (domain !== "pivot-modulation") addError(errors, "corpus.domain", "expected pivot-modulation");
  if (!Array.isArray(raw.searches) || raw.searches.length !== 1) {
    addError(errors, "corpus.searches", "expected the single initial C-to-G search");
    return { status: "error", errors };
  }
  const search = parseSearch(raw.searches[0], "corpus.searches[0]", errors);
  return errors.length === 0 && search
    ? { status: "ready", corpus: { schemaVersion: 1, domain: "pivot-modulation", searches: [search] } }
    : { status: "error", errors };
};
