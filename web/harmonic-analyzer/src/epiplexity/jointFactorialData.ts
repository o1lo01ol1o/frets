import {
  addError,
  isRecord,
  parseEnum,
  parseFiniteNumber,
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
  type HarmonyVoice,
} from "./harmonyData";

const LEVELS = ["low", "high"] as const;
const ACCENTS = ["unaccented", "secondary", "primary"] as const;
const DEGREES = ["I", "II", "III", "IV", "V", "VI", "VII"] as const;
const FUNCTIONS = ["tonic", "predominant", "dominant"] as const;

export type FactorLevel = (typeof LEVELS)[number];

export type FactorialRhythmSpan = Readonly<{
  onset: ExactRational;
  duration: ExactRational;
  accent: (typeof ACCENTS)[number];
  degree: (typeof DEGREES)[number];
  function: (typeof FUNCTIONS)[number];
}>;

export type JointFactorialCell = Readonly<{
  id: string;
  pitchLevel: FactorLevel;
  rhythmLevel: FactorLevel;
  pitchScore: number;
  rhythmScore: number;
  jointScore: number;
  source: AnalyzedHarmonyChord;
  target: AnalyzedHarmonyChord;
  pitchFrames: readonly (readonly HarmonyVoice[])[];
  transitionFrames: readonly [readonly HarmonyVoice[], readonly HarmonyVoice[]];
  pitchFitCost: ExactRational;
  pitchFit: HarmonyFitEvidence;
  rhythmSpans: readonly FactorialRhythmSpan[];
}>;

export type JointFactorialCorpus = Readonly<{
  schemaVersion: 1;
  domain: "joint-pitch-rhythm";
  title: string;
  bpm: number;
  cells: readonly [JointFactorialCell, JointFactorialCell, JointFactorialCell, JointFactorialCell];
}>;

export type JointFactorialParseResult =
  | Readonly<{ status: "ready"; corpus: JointFactorialCorpus }>
  | Readonly<{ status: "error"; errors: readonly string[] }>;

const parseRhythmSpan = (
  value: unknown,
  path: string,
  errors: string[],
): FactorialRhythmSpan | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a rational cadence span");
  const onset = parseRational(value.onset, `${path}.onset`, errors);
  const duration = parseRational(value.duration, `${path}.duration`, errors);
  const accent = parseEnum(value.accent, ACCENTS, `${path}.accent`, errors);
  const degree = parseEnum(value.degree, DEGREES, `${path}.degree`, errors);
  const harmonicFunction = parseEnum(value.function, FUNCTIONS, `${path}.function`, errors);
  if (duration && duration.value <= 0) {
    addError(errors, `${path}.duration`, "must be strictly positive");
    return undefined;
  }
  return onset && duration && accent && degree && harmonicFunction
    ? { onset, duration, accent, degree, function: harmonicFunction }
    : undefined;
};

const parseCell = (
  value: unknown,
  path: string,
  errors: string[],
): JointFactorialCell | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a factorial cell");
  const id = parseString(value.id, `${path}.id`, errors);
  const pitchLevel = parseEnum(value.pitchLevel, LEVELS, `${path}.pitchLevel`, errors);
  const rhythmLevel = parseEnum(value.rhythmLevel, LEVELS, `${path}.rhythmLevel`, errors);
  const pitchScore = parseFiniteNumber(value.pitchScore, `${path}.pitchScore`, errors);
  const rhythmScore = parseFiniteNumber(value.rhythmScore, `${path}.rhythmScore`, errors);
  const jointScore = parseFiniteNumber(value.jointScore, `${path}.jointScore`, errors);
  const source = parseAnalyzedChord(value.source, `${path}.source`, errors);
  const target = parseAnalyzedChord(value.target, `${path}.target`, errors);
  const pitchFitCost = parseRational(value.pitchFitCost, `${path}.pitchFitCost`, errors);
  const pitchFit = parseFit(value.pitchFit, `${path}.pitchFit`, errors);

  let pitchFrames: readonly (readonly HarmonyVoice[])[] | undefined;
  if (!Array.isArray(value.pitchFrames) || value.pitchFrames.length !== 9) {
    addError(errors, `${path}.pitchFrames`, "expected the canonical nine-frame pitch transition");
  } else {
    const parsed = value.pitchFrames.map((frame, index) =>
      parseVoiceList(frame, `${path}.pitchFrames[${index}]`, errors),
    );
    if (allDefined(parsed)) pitchFrames = parsed;
  }

  let rhythmSpans: readonly FactorialRhythmSpan[] | undefined;
  if (!Array.isArray(value.rhythmSpans) || value.rhythmSpans.length !== 4) {
    addError(errors, `${path}.rhythmSpans`, "expected four exact functional spans");
  } else {
    const parsed = value.rhythmSpans.map((span, index) =>
      parseRhythmSpan(span, `${path}.rhythmSpans[${index}]`, errors),
    );
    if (allDefined(parsed)) rhythmSpans = parsed;
  }

  for (const score of [pitchScore, rhythmScore, jointScore]) {
    if (score !== undefined && score < 0) addError(errors, path, "all epiplexity scores must be non-negative");
  }
  if (id && pitchLevel && rhythmLevel && id !== `${pitchLevel}-pitch-${rhythmLevel}-rhythm`) {
    addError(errors, `${path}.id`, "must agree with both factor labels");
  }
  if (source && target && pitchFrames) {
    if (!samePitchMultiset(source.voices, pitchFrames[0]!) || !samePitchMultiset(target.voices, pitchFrames[8]!)) {
      addError(errors, `${path}.pitchFrames`, "must preserve the checked pitch endpoints");
    }
    if (sameVoiceFrame(pitchFrames[3]!, pitchFrames[6]!)) {
      addError(errors, `${path}.pitchFrames`, "auditioned transition frames must be distinct");
    }
  }
  if (rhythmSpans) {
    let cursor = 0;
    rhythmSpans.forEach((span, index) => {
      const onset = span.onset.value;
      if (Math.abs(onset - cursor) > 1e-10) {
        addError(errors, `${path}.rhythmSpans[${index}].onset`, "spans must be contiguous");
      }
      cursor += span.duration.value;
    });
    if (Math.abs(cursor - 4) > 1e-10) {
      addError(errors, `${path}.rhythmSpans`, "must fill exactly four beats");
    }
    if (source && target) {
      if (rhythmSpans[0]?.degree !== source.analysis.degree || rhythmSpans[3]?.degree !== target.analysis.degree) {
        addError(errors, `${path}.rhythmSpans`, "functional endpoints must agree with pitch endpoints");
      }
    }
  }

  return id && pitchLevel && rhythmLevel && pitchScore !== undefined && rhythmScore !== undefined && jointScore !== undefined && source && target && pitchFrames && pitchFitCost && pitchFit && rhythmSpans
    ? {
        id,
        pitchLevel,
        rhythmLevel,
        pitchScore,
        rhythmScore,
        jointScore,
        source,
        target,
        pitchFrames,
        transitionFrames: [pitchFrames[3]!, pitchFrames[6]!],
        pitchFitCost,
        pitchFit,
        rhythmSpans,
      }
    : undefined;
};

export const parseJointFactorialCorpus = (raw: unknown): JointFactorialParseResult => {
  const errors: string[] = [];
  if (!isRecord(raw)) return { status: "error", errors: ["corpus: expected an object"] };
  const schemaVersion = parsePositiveInteger(raw.schemaVersion, "corpus.schemaVersion", errors);
  const domain = parseString(raw.domain, "corpus.domain", errors);
  const title = parseString(raw.title, "corpus.title", errors);
  const bpm = parsePositiveInteger(raw.bpm, "corpus.bpm", errors);
  if (schemaVersion !== 1) addError(errors, "corpus.schemaVersion", "expected schema version 1");
  if (domain !== "joint-pitch-rhythm") addError(errors, "corpus.domain", "expected joint-pitch-rhythm");
  if (!Array.isArray(raw.cells) || raw.cells.length !== 4) {
    addError(errors, "corpus.cells", "expected a complete 2×2 matrix");
    return { status: "error", errors };
  }
  const parsed = raw.cells.map((cell, index) => parseCell(cell, `corpus.cells[${index}]`, errors));
  if (allDefined(parsed)) {
    const coordinates = new Set(parsed.map((cell) => `${cell.pitchLevel}-${cell.rhythmLevel}`));
    if (coordinates.size !== 4) addError(errors, "corpus.cells", "factor coordinates must be unique and complete");
    const byCoordinate = new Map(parsed.map((cell) => [`${cell.pitchLevel}-${cell.rhythmLevel}`, cell]));
    const lowLow = byCoordinate.get("low-low");
    const lowHigh = byCoordinate.get("low-high");
    const highLow = byCoordinate.get("high-low");
    const highHigh = byCoordinate.get("high-high");
    if (lowLow && lowHigh && highLow && highHigh) {
      if (lowLow.pitchScore !== lowHigh.pitchScore || highLow.pitchScore !== highHigh.pitchScore) {
        addError(errors, "corpus.cells", "pitch score must remain fixed across rhythm levels");
      }
      if (lowLow.rhythmScore !== highLow.rhythmScore || lowHigh.rhythmScore !== highHigh.rhythmScore) {
        addError(errors, "corpus.cells", "rhythm score must remain fixed across pitch levels");
      }
      if (!(lowLow.pitchScore < highLow.pitchScore && lowLow.rhythmScore < lowHigh.rhythmScore)) {
        addError(errors, "corpus.cells", "high levels must exceed their low controls");
      }
    }
  }
  return errors.length === 0 && title && bpm !== undefined && allDefined(parsed)
    ? { status: "ready", corpus: { schemaVersion: 1, domain: "joint-pitch-rhythm", title, bpm, cells: parsed as unknown as JointFactorialCorpus["cells"] } }
    : { status: "error", errors };
};
