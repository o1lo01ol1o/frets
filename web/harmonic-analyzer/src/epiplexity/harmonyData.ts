import {
  MAX_BROWSER_MIDI_VOICES,
  addError,
  isRecord,
  parseEnum,
  parseFiniteNumber,
  parseInteger,
  parseNonNegativeInteger,
  parsePositiveInteger,
  parseRational,
  parseString,
  type ExactRational,
} from "./boundaryParsing";

const PITCH_LETTERS = ["C", "D", "E", "F", "G", "A", "B"] as const;
const ACCIDENTALS = ["double-flat", "flat", "natural", "sharp", "double-sharp"] as const;
const MODES = ["major", "natural-minor", "harmonic-minor"] as const;
const DEGREES = ["I", "II", "III", "IV", "V", "VI", "VII"] as const;
const FUNCTIONS = ["tonic", "predominant", "dominant"] as const;
const ORIGINS = ["diatonic", "borrowed"] as const;
const CHORD_MEMBERS = [
  "root",
  "third",
  "fifth",
  "seventh",
  "ninth",
  "eleventh",
  "thirteenth",
  "added-sixth",
] as const;
const ROLE_KINDS = ["unlabelled", "bass", "tenor", "alto", "soprano", "numbered"] as const;
const HARMONY_PROBES = [
  "source-note-count",
  "image-note-count",
  "target-note-count",
  "match-count",
  "edit-count",
  "common-tone-count",
  "inserted-voice-count",
  "removed-voice-count",
  "total-semitone-travel",
  "maximum-semitone-step",
  "pitch-class-fit",
  "crossing-count",
  "range-violation-count",
  "parallel-motion-count",
  "contrary-motion-count",
  "doubling-change",
  "collision-excess",
  "arrow-magnitude",
  "total-fit-cost",
  "functional-endpoint-error",
] as const;

type PitchLetter = (typeof PITCH_LETTERS)[number];
type Accidental = (typeof ACCIDENTALS)[number];
export type HarmonyMode = (typeof MODES)[number];
export type ScaleDegree = (typeof DEGREES)[number];
export type DiatonicFunction = (typeof FUNCTIONS)[number];
export type HarmonyProbeName = (typeof HARMONY_PROBES)[number];

export type Spelling = Readonly<{ letter: PitchLetter; accidental: Accidental }>;
export type KeySignature = Readonly<{
  fifths: number;
  accidentals: readonly Spelling[];
}>;
export type KeyContext = Readonly<{
  tonic: Spelling;
  mode: HarmonyMode;
  signature: KeySignature;
}>;

export type HarmonyVoiceRole =
  | Readonly<{ kind: "unlabelled" | "bass" | "tenor" | "alto" | "soprano" }>
  | Readonly<{ kind: "numbered"; index: number }>;

export type HarmonyVoice = Readonly<{
  id: number;
  role: HarmonyVoiceRole;
  midi: number;
}>;

export type ChordAnalysis = Readonly<{
  origin: (typeof ORIGINS)[number];
  borrowedFrom: HarmonyMode | null;
  degree: ScaleDegree;
  function: DiatonicFunction;
  formula: readonly (typeof CHORD_MEMBERS)[number][];
  expectedPitchClasses: readonly number[];
}>;

export type AnalyzedHarmonyChord = Readonly<{
  key: KeyContext;
  analysis: ChordAnalysis;
  voices: readonly HarmonyVoice[];
}>;

export type HarmonyArrow = Readonly<{
  globalDisplacement: number;
  voiceDisplacements: readonly Readonly<{ voiceId: number; semitones: number }>[];
}>;

export type HarmonyFitMatch = Readonly<{
  trajectoryId: number;
  source: HarmonyVoice;
  image: HarmonyVoice;
  target: HarmonyVoice;
  semitoneDistance: number;
  pitchClassDistance: number;
}>;

export type HarmonyFitEvidence = Readonly<{
  matches: readonly HarmonyFitMatch[];
  removed: readonly HarmonyVoice[];
  inserted: readonly Readonly<{ trajectoryId: number; target: HarmonyVoice }>[];
  collisions: readonly Readonly<{ midi: number; voiceIds: readonly number[] }>[];
  crossingCount: number;
}>;

export type HarmonyProbeAnswer =
  | Readonly<{ kind: "count"; value: number }>
  | Readonly<{ kind: "magnitude"; value: ExactRational }>;

export type HarmonyProbeObservation = Readonly<{
  probe: HarmonyProbeName;
  answer: HarmonyProbeAnswer;
}>;

export type HarmonicBlendResult = Readonly<{
  id: string;
  ordinal: number;
  rank: number;
  percentile: number;
  reservoirScore: number;
  fitCost: ExactRational;
  affineImageFrame: number;
  arrow: HarmonyArrow;
  frames: readonly (readonly HarmonyVoice[])[];
  affineImage: readonly HarmonyVoice[];
  transitionFrameIndices: readonly [3, 6];
  transitionFrames: readonly [readonly HarmonyVoice[], readonly HarmonyVoice[]];
  fit: HarmonyFitEvidence;
  probes: readonly HarmonyProbeObservation[];
}>;

export type HarmonicBlendResults = readonly [
  HarmonicBlendResult,
  HarmonicBlendResult,
  HarmonicBlendResult,
  HarmonicBlendResult,
  HarmonicBlendResult,
  HarmonicBlendResult,
  HarmonicBlendResult,
  HarmonicBlendResult,
];

export type HarmonicBlendSearch = Readonly<{
  id: string;
  title: string;
  sourceName: string;
  targetName: string;
  description: string;
  bpm: number;
  source: AnalyzedHarmonyChord;
  target: AnalyzedHarmonyChord;
  candidatePoolSize: number;
  frontierSize: number;
  results: HarmonicBlendResults;
}>;

export type HarmonicCorpus = Readonly<{
  schemaVersion: 1;
  domain: "functional-harmony";
  searches: readonly HarmonicBlendSearch[];
}>;

export type HarmonicCorpusParseResult =
  | Readonly<{ status: "ready"; corpus: HarmonicCorpus }>
  | Readonly<{ status: "error"; errors: readonly string[] }>;

export const allDefined = <Value>(values: readonly (Value | undefined)[]): values is Value[] =>
  values.every((value) => value !== undefined);

const parseSpelling = (
  value: unknown,
  path: string,
  errors: string[],
): Spelling | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a spelling object");
  const letter = parseEnum(value.letter, PITCH_LETTERS, `${path}.letter`, errors);
  const accidental = parseEnum(value.accidental, ACCIDENTALS, `${path}.accidental`, errors);
  return letter !== undefined && accidental !== undefined ? { letter, accidental } : undefined;
};

const parseKeyContext = (
  value: unknown,
  path: string,
  errors: string[],
): KeyContext | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a key context");
  const tonic = parseSpelling(value.tonic, `${path}.tonic`, errors);
  const mode = parseEnum(value.mode, MODES, `${path}.mode`, errors);
  let signature: KeySignature | undefined;
  if (!isRecord(value.signature)) {
    signature = addError(errors, `${path}.signature`, "expected a key-signature object");
  } else {
    const fifths = parseInteger(value.signature.fifths, `${path}.signature.fifths`, errors);
    const rawAccidentals = value.signature.accidentals;
    if (!Array.isArray(rawAccidentals)) {
      addError(errors, `${path}.signature.accidentals`, "expected an accidental array");
    } else {
      const parsed = rawAccidentals.map((entry, index) =>
        parseSpelling(entry, `${path}.signature.accidentals[${index}]`, errors),
      );
      if (fifths !== undefined && allDefined(parsed)) {
        if (fifths < -7 || fifths > 7) {
          addError(errors, `${path}.signature.fifths`, "must lie in the conventional -7..7 range");
        } else if (parsed.length !== Math.abs(fifths)) {
          addError(errors, `${path}.signature.accidentals`, "must agree with the signed fifth count");
        } else {
          signature = { fifths, accidentals: parsed };
        }
      }
    }
  }
  return tonic && mode && signature ? { tonic, mode, signature } : undefined;
};

const parseRole = (
  value: unknown,
  path: string,
  errors: string[],
): HarmonyVoiceRole | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a voice-role object");
  const kind = parseEnum(value.kind, ROLE_KINDS, `${path}.kind`, errors);
  if (kind === undefined) return undefined;
  if (kind === "numbered") {
    const index = parseNonNegativeInteger(value.index, `${path}.index`, errors);
    return index === undefined ? undefined : { kind, index };
  }
  return { kind };
};

const parseVoice = (
  value: unknown,
  path: string,
  errors: string[],
): HarmonyVoice | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a registered voice");
  const id = parseNonNegativeInteger(value.id, `${path}.id`, errors);
  const role = parseRole(value.role, `${path}.role`, errors);
  const midi = parseInteger(value.midi, `${path}.midi`, errors);
  if (midi !== undefined && (midi < 0 || midi > 127)) {
    addError(errors, `${path}.midi`, "must lie in the browser MIDI range 0..127");
    return undefined;
  }
  return id !== undefined && role !== undefined && midi !== undefined ? { id, role, midi } : undefined;
};

export const parseVoiceList = (
  value: unknown,
  path: string,
  errors: string[],
): readonly HarmonyVoice[] | undefined => {
  if (!Array.isArray(value)) return addError(errors, path, "expected a voice array");
  if (value.length === 0 || value.length > MAX_BROWSER_MIDI_VOICES) {
    return addError(errors, path, `expected 1..${MAX_BROWSER_MIDI_VOICES} voices`);
  }
  const voices = value.map((entry, index) => parseVoice(entry, `${path}[${index}]`, errors));
  if (!allDefined(voices)) return undefined;
  const ids = voices.map((voice) => voice.id);
  if (new Set(ids).size !== ids.length) {
    return addError(errors, path, "voice identities must be unique within a frame");
  }
  return voices;
};

const parsePitchClassText = (
  value: unknown,
  path: string,
  errors: string[],
): number | undefined => {
  if (typeof value !== "string" || !/^\d+$/.test(value)) {
    return addError(errors, path, "expected a pitch class encoded as integer text");
  }
  const parsed = Number(value);
  return Number.isInteger(parsed) && parsed >= 0 && parsed < 12
    ? parsed
    : addError(errors, path, "expected a pitch class from 0 through 11");
};

const parseAnalysis = (
  value: unknown,
  path: string,
  errors: string[],
): ChordAnalysis | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a chord analysis");
  const origin = parseEnum(value.origin, ORIGINS, `${path}.origin`, errors);
  const degree = parseEnum(value.degree, DEGREES, `${path}.degree`, errors);
  const harmonicFunction = parseEnum(value.function, FUNCTIONS, `${path}.function`, errors);

  let borrowedFrom: HarmonyMode | null | undefined;
  if (value.borrowedFrom === null) borrowedFrom = null;
  else borrowedFrom = parseEnum(value.borrowedFrom, MODES, `${path}.borrowedFrom`, errors);

  let formula: readonly (typeof CHORD_MEMBERS)[number][] | undefined;
  if (!Array.isArray(value.formula)) {
    formula = addError(errors, `${path}.formula`, "expected a chord-member array");
  } else {
    const parsed = value.formula.map((entry, index) =>
      parseEnum(entry, CHORD_MEMBERS, `${path}.formula[${index}]`, errors),
    );
    if (allDefined(parsed)) {
      if (parsed.length === 0 || !parsed.includes("root") || new Set(parsed).size !== parsed.length) {
        addError(errors, `${path}.formula`, "must be non-empty, contain root, and contain no duplicates");
      } else formula = parsed;
    }
  }

  let expectedPitchClasses: readonly number[] | undefined;
  if (!Array.isArray(value.expectedPitchClasses)) {
    expectedPitchClasses = addError(errors, `${path}.expectedPitchClasses`, "expected an array");
  } else {
    const parsed = value.expectedPitchClasses.map((entry, index) =>
      parsePitchClassText(entry, `${path}.expectedPitchClasses[${index}]`, errors),
    );
    if (allDefined(parsed)) expectedPitchClasses = parsed;
  }

  if (origin === "diatonic" && borrowedFrom !== null) {
    addError(errors, `${path}.borrowedFrom`, "must be null for a diatonic analysis");
    return undefined;
  }
  if (origin === "borrowed" && borrowedFrom == null) {
    addError(errors, `${path}.borrowedFrom`, "must name the source mode for a borrowed analysis");
    return undefined;
  }

  return origin && degree && harmonicFunction && borrowedFrom !== undefined && formula && expectedPitchClasses
    ? { origin, borrowedFrom, degree, function: harmonicFunction, formula, expectedPitchClasses }
    : undefined;
};

const pitchClasses = (voices: readonly HarmonyVoice[]): number[] =>
  [...new Set(voices.map((voice) => ((voice.midi % 12) + 12) % 12))].sort((a, b) => a - b);

const sameNumbers = (first: readonly number[], second: readonly number[]): boolean =>
  first.length === second.length && first.every((value, index) => value === second[index]);

export const parseAnalyzedChord = (
  value: unknown,
  path: string,
  errors: string[],
): AnalyzedHarmonyChord | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected an analyzed chord");
  const key = parseKeyContext(value.key, `${path}.key`, errors);
  const analysis = parseAnalysis(value.analysis, `${path}.analysis`, errors);
  const voices = parseVoiceList(value.voices, `${path}.voices`, errors);
  if (!key || !analysis || !voices) return undefined;
  if (!sameNumbers(pitchClasses(voices), [...analysis.expectedPitchClasses].sort((a, b) => a - b))) {
    addError(errors, path, "registered voices must realize the checked functional support");
    return undefined;
  }
  return { key, analysis, voices };
};

const parseArrow = (
  value: unknown,
  path: string,
  errors: string[],
): HarmonyArrow | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected an arrow object");
  const globalDisplacement = parseInteger(
    value.globalDisplacement,
    `${path}.globalDisplacement`,
    errors,
  );
  if (!Array.isArray(value.voiceDisplacements)) {
    addError(errors, `${path}.voiceDisplacements`, "expected an array");
    return undefined;
  }
  const parsed = value.voiceDisplacements.map((entry, index) => {
    const entryPath = `${path}.voiceDisplacements[${index}]`;
    if (!isRecord(entry)) return addError(errors, entryPath, "expected a displacement object");
    const voiceId = parseNonNegativeInteger(entry.voiceId, `${entryPath}.voiceId`, errors);
    const semitones = parseInteger(entry.semitones, `${entryPath}.semitones`, errors);
    return voiceId !== undefined && semitones !== undefined ? { voiceId, semitones } : undefined;
  });
  if (globalDisplacement === undefined || !allDefined(parsed)) return undefined;
  if (new Set(parsed.map((entry) => entry.voiceId)).size !== parsed.length) {
    return addError(errors, `${path}.voiceDisplacements`, "voice IDs must be unique");
  }
  return { globalDisplacement, voiceDisplacements: parsed };
};

const parseFitMatch = (
  value: unknown,
  path: string,
  errors: string[],
): HarmonyFitMatch | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a fit match");
  const trajectoryId = parseNonNegativeInteger(value.trajectoryId, `${path}.trajectoryId`, errors);
  const source = parseVoice(value.source, `${path}.source`, errors);
  const image = parseVoice(value.image, `${path}.image`, errors);
  const target = parseVoice(value.target, `${path}.target`, errors);
  const semitoneDistance = parseNonNegativeInteger(
    value.semitoneDistance,
    `${path}.semitoneDistance`,
    errors,
  );
  const pitchClassDistance = parseNonNegativeInteger(
    value.pitchClassDistance,
    `${path}.pitchClassDistance`,
    errors,
  );
  return trajectoryId !== undefined && source && image && target && semitoneDistance !== undefined && pitchClassDistance !== undefined
    ? { trajectoryId, source, image, target, semitoneDistance, pitchClassDistance }
    : undefined;
};

export const parseFit = (
  value: unknown,
  path: string,
  errors: string[],
): HarmonyFitEvidence | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected fit evidence");
  if (!Array.isArray(value.matches) || !Array.isArray(value.removed) || !Array.isArray(value.inserted) || !Array.isArray(value.collisions)) {
    return addError(errors, path, "matches, removed, inserted, and collisions must be arrays");
  }
  const matches = value.matches.map((entry, index) =>
    parseFitMatch(entry, `${path}.matches[${index}]`, errors),
  );
  const removed = value.removed.map((entry, index) =>
    parseVoice(entry, `${path}.removed[${index}]`, errors),
  );
  const inserted = value.inserted.map((entry, index) => {
    const entryPath = `${path}.inserted[${index}]`;
    if (!isRecord(entry)) return addError(errors, entryPath, "expected inserted-voice evidence");
    const trajectoryId = parseNonNegativeInteger(entry.trajectoryId, `${entryPath}.trajectoryId`, errors);
    const target = parseVoice(entry.target, `${entryPath}.target`, errors);
    return trajectoryId !== undefined && target ? { trajectoryId, target } : undefined;
  });
  const collisions = value.collisions.map((entry, index) => {
    const entryPath = `${path}.collisions[${index}]`;
    if (!isRecord(entry) || !Array.isArray(entry.voiceIds)) {
      return addError(errors, entryPath, "expected collision evidence");
    }
    const midi = parseInteger(entry.midi, `${entryPath}.midi`, errors);
    const voiceIds = entry.voiceIds.map((id, voiceIndex) =>
      parseNonNegativeInteger(id, `${entryPath}.voiceIds[${voiceIndex}]`, errors),
    );
    return midi !== undefined && allDefined(voiceIds) && voiceIds.length >= 2
      ? { midi, voiceIds }
      : undefined;
  });
  const crossingCount = parseNonNegativeInteger(value.crossingCount, `${path}.crossingCount`, errors);
  if (!allDefined(matches) || !allDefined(removed) || !allDefined(inserted) || !allDefined(collisions) || crossingCount === undefined) {
    return undefined;
  }
  const trajectoryIds = [
    ...matches.map((entry) => entry.trajectoryId),
    ...removed.map((entry) => entry.id),
    ...inserted.map((entry) => entry.trajectoryId),
  ];
  if (new Set(trajectoryIds).size !== trajectoryIds.length) {
    return addError(errors, path, "matched, removed, and inserted trajectory identities must be disjoint");
  }
  return { matches, removed, inserted, collisions, crossingCount };
};

const parseProbe = (
  value: unknown,
  path: string,
  errors: string[],
): HarmonyProbeObservation | undefined => {
  if (!isRecord(value) || !isRecord(value.answer)) {
    return addError(errors, path, "expected a probe observation");
  }
  const probe = parseEnum(value.probe, HARMONY_PROBES, `${path}.probe`, errors);
  const kind = parseEnum(value.answer.kind, ["count", "magnitude"] as const, `${path}.answer.kind`, errors);
  if (probe === undefined || kind === undefined) return undefined;
  if (kind === "count") {
    const count = parseNonNegativeInteger(value.answer.value, `${path}.answer.value`, errors);
    return count === undefined ? undefined : { probe, answer: { kind, value: count } };
  }
  const magnitude = parseRational(value.answer.value, `${path}.answer.value`, errors);
  return magnitude === undefined ? undefined : { probe, answer: { kind, value: magnitude } };
};

export const sameVoiceFrame = (
  first: readonly HarmonyVoice[],
  second: readonly HarmonyVoice[],
): boolean =>
  first.length === second.length &&
  first.every((voice, index) => {
    const other = second[index];
    return other !== undefined && voice.id === other.id && voice.midi === other.midi;
  });

export const samePitchMultiset = (
  first: readonly HarmonyVoice[],
  second: readonly HarmonyVoice[],
): boolean => {
  const firstMidi = first.map((voice) => voice.midi).sort((a, b) => a - b);
  const secondMidi = second.map((voice) => voice.midi).sort((a, b) => a - b);
  return sameNumbers(firstMidi, secondMidi);
};

const parseResult = (
  value: unknown,
  path: string,
  source: AnalyzedHarmonyChord,
  target: AnalyzedHarmonyChord,
  errors: string[],
): HarmonicBlendResult | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a result object");
  const id = parseString(value.id, `${path}.id`, errors);
  const ordinal = parsePositiveInteger(value.ordinal, `${path}.ordinal`, errors);
  const rank = parsePositiveInteger(value.rank, `${path}.rank`, errors);
  const percentile = parseFiniteNumber(value.percentile, `${path}.percentile`, errors);
  const reservoirScore = parseFiniteNumber(value.reservoirScore, `${path}.reservoirScore`, errors);
  const fitCost = parseRational(value.fitCost, `${path}.fitCost`, errors);
  const affineImageFrame = parseNonNegativeInteger(
    value.affineImageFrame,
    `${path}.affineImageFrame`,
    errors,
  );
  const arrow = parseArrow(value.arrow, `${path}.arrow`, errors);
  const fit = parseFit(value.fit, `${path}.fit`, errors);

  let frames: readonly (readonly HarmonyVoice[])[] | undefined;
  if (!Array.isArray(value.frames)) frames = addError(errors, `${path}.frames`, "expected an array");
  else {
    const parsed = value.frames.map((frame, index) =>
      parseVoiceList(frame, `${path}.frames[${index}]`, errors),
    );
    if (allDefined(parsed)) frames = parsed;
  }

  let probes: readonly HarmonyProbeObservation[] | undefined;
  if (!Array.isArray(value.probes)) probes = addError(errors, `${path}.probes`, "expected an array");
  else {
    const parsed = value.probes.map((probe, index) =>
      parseProbe(probe, `${path}.probes[${index}]`, errors),
    );
    if (allDefined(parsed)) probes = parsed;
  }

  if (id === undefined || ordinal === undefined || rank === undefined || percentile === undefined || reservoirScore === undefined || fitCost === undefined || affineImageFrame === undefined || !arrow || !fit || !frames || !probes) {
    return undefined;
  }
  if (percentile < 0 || percentile > 1) {
    return addError(errors, `${path}.percentile`, "must lie between zero and one");
  }
  if (fitCost.value < 0) return addError(errors, `${path}.fitCost`, "must be non-negative");
  if (frames.length !== 9) return addError(errors, `${path}.frames`, "expected exactly nine path frames");
  if (affineImageFrame !== 4) return addError(errors, `${path}.affineImageFrame`, "expected the shared image frame at index four");
  if (!sameVoiceFrame(frames[0] ?? [], source.voices)) {
    return addError(errors, `${path}.frames[0]`, "must equal the declared source voices");
  }
  if (!samePitchMultiset(frames[8] ?? [], target.voices)) {
    return addError(errors, `${path}.frames[8]`, "must realize the declared target pitch multiset");
  }
  const firstTransition = frames[3];
  const secondTransition = frames[6];
  const affineImage = frames[4];
  if (!firstTransition || !secondTransition || !affineImage) {
    return addError(errors, `${path}.frames`, "must contain checked interior and image frames");
  }
  if (sameVoiceFrame(firstTransition, secondTransition)) {
    return addError(errors, `${path}.frames`, "interior transition frames must differ");
  }
  if (probes.length !== HARMONY_PROBES.length || new Set(probes.map((probe) => probe.probe)).size !== HARMONY_PROBES.length) {
    return addError(errors, `${path}.probes`, "must contain every harmony probe exactly once");
  }
  const endpointProbe = probes.find((probe) => probe.probe === "functional-endpoint-error");
  if (endpointProbe?.answer.kind !== "count" || endpointProbe.answer.value !== 0) {
    return addError(errors, `${path}.probes`, "functional endpoint evidence must be exact");
  }
  return {
    id,
    ordinal,
    rank,
    percentile,
    reservoirScore,
    fitCost,
    affineImageFrame,
    arrow,
    frames,
    affineImage,
    transitionFrameIndices: [3, 6],
    transitionFrames: [firstTransition, secondTransition],
    fit,
    probes,
  };
};

const strictlyIncreasing = (values: readonly number[]): boolean =>
  values.every((value, index) => index === 0 || value > (values[index - 1] ?? value));
const nondecreasing = (values: readonly number[]): boolean =>
  values.every((value, index) => index === 0 || value >= (values[index - 1] ?? value));

const parseSearch = (
  value: unknown,
  index: number,
  errors: string[],
): HarmonicBlendSearch | undefined => {
  const path = `searches[${index}]`;
  if (!isRecord(value)) return addError(errors, path, "expected a search object");
  const id = parseString(value.id, `${path}.id`, errors);
  const title = parseString(value.title, `${path}.title`, errors);
  const sourceName = parseString(value.sourceName, `${path}.sourceName`, errors);
  const targetName = parseString(value.targetName, `${path}.targetName`, errors);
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

  let results: readonly HarmonicBlendResult[] | undefined;
  if (!Array.isArray(value.results) || !source || !target) {
    results = addError(errors, `${path}.results`, "expected results after valid endpoints");
  } else {
    const parsed = value.results.map((entry, resultIndex) =>
      parseResult(entry, `${path}.results[${resultIndex}]`, source, target, errors),
    );
    if (allDefined(parsed)) results = parsed;
  }

  if (!id || !title || !sourceName || !targetName || !description || bpm === undefined || !source || !target || candidatePoolSize === undefined || frontierSize === undefined || !results) {
    return undefined;
  }
  if (JSON.stringify(source.key) !== JSON.stringify(target.key)) {
    return addError(errors, path, "fixed-key searches must retain one source/target key context");
  }
  if (results.length !== 8) return addError(errors, `${path}.results`, "expected exactly eight strata");
  if (candidatePoolSize < 8 || frontierSize > candidatePoolSize) {
    return addError(errors, path, "candidate/frontier counts are inconsistent");
  }
  if (!results.every((result, resultIndex) => result.ordinal === resultIndex + 1)) {
    return addError(errors, `${path}.results`, "ordinals must be contiguous from one");
  }
  if (!strictlyIncreasing(results.map((result) => result.rank))) {
    return addError(errors, `${path}.results`, "ranks must be strictly increasing");
  }
  if (!strictlyIncreasing(results.map((result) => result.percentile))) {
    return addError(errors, `${path}.results`, "percentiles must be strictly increasing");
  }
  if (!nondecreasing(results.map((result) => result.reservoirScore))) {
    return addError(errors, `${path}.results`, "reservoir scores must be nondecreasing");
  }
  const inRankBin = results.every((result, resultIndex) => {
    const first = Math.floor((resultIndex * candidatePoolSize) / 8) + 1;
    const last = Math.floor(((resultIndex + 1) * candidatePoolSize) / 8);
    return result.rank >= first && result.rank <= last;
  });
  if (!inRankBin) return addError(errors, `${path}.results`, "selected ranks must occupy their empirical strata");
  return {
    id,
    title,
    sourceName,
    targetName,
    description,
    bpm,
    source,
    target,
    candidatePoolSize,
    frontierSize,
    results: results as HarmonicBlendResults,
  };
};

export const parseHarmonicCorpus = (raw: unknown): HarmonicCorpusParseResult => {
  const errors: string[] = [];
  if (!isRecord(raw)) return { status: "error", errors: ["corpus: expected an object"] };
  if (raw.schemaVersion !== 1) errors.push("schemaVersion: expected version 1");
  if (raw.domain !== "functional-harmony") errors.push("domain: expected functional-harmony");
  if (!Array.isArray(raw.searches)) {
    errors.push("searches: expected an array");
    return { status: "error", errors };
  }
  const parsed = raw.searches.map((entry, index) => parseSearch(entry, index, errors));
  const searches = parsed.filter((entry): entry is HarmonicBlendSearch => entry !== undefined);
  if (searches.length !== 8) errors.push(`searches: expected exactly 8 searches, found ${searches.length}`);
  const ids = searches.map((search) => search.id);
  if (new Set(ids).size !== ids.length) errors.push("searches: IDs must be unique");
  return errors.length > 0
    ? { status: "error", errors }
    : { status: "ready", corpus: { schemaVersion: 1, domain: "functional-harmony", searches } };
};
