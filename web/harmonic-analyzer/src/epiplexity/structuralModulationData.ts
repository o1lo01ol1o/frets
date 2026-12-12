import rawCorpus from "../generated/structuralModulations.json";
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
import type { HarmonyVoice, HarmonyVoiceRole, ScaleDegree } from "./harmonyData";

const DEGREES = ["I", "II", "III", "IV", "V", "VI", "VII"] as const;
const ORIENTATIONS = ["preserving", "reversing"] as const;
const STRUCTURAL_PROBES = [
  "cadence-degree-count",
  "cadence-tone-count",
  "proper-subset-ambiguity",
  "minimum-proper-subset-fiber",
  "modulator-order",
  "modulator-orientation",
  "quantum-seed-size",
  "quantum-size",
  "quantum-expansion",
  "target-intersection-size",
  "pivot-count",
  "pivot-tone-coverage",
  "source-target-scale-overlap",
  "neutral-chord-count",
  "neutral-source-degree-total",
  "neutral-target-degree-total",
  "neutral-ordering-motion",
  "neutral-to-turning-distance",
  "turning-degree",
  "turning-support-size",
  "consolidation-length",
  "tetrad-chain-length",
  "tetrad-shared-tone-total",
  "tetrad-shared-tone-minimum",
] as const;
const REALIZATION_PROBES = [
  "frame-count",
  "neutral-frame-count",
  "fit-count",
  "total-fit-cost",
  "maximum-fit-cost",
  "total-semitone-travel",
  "total-pitch-class-travel",
  "adjacent-common-tones",
  "inserted-voice-count",
  "removed-voice-count",
  "crossing-count",
  "voice-count-variation",
] as const;

export type StructuralProbeName = (typeof STRUCTURAL_PROBES)[number];
export type StructuralRealizationProbeName = (typeof REALIZATION_PROBES)[number];
export type StructuralProbeAnswer =
  | Readonly<{ kind: "count"; value: number }>
  | Readonly<{ kind: "magnitude"; value: ExactRational }>;
export type StructuralProbeObservation<Name extends string> = Readonly<{
  probe: Name;
  answer: StructuralProbeAnswer;
}>;

export type StructuralFrameRole =
  | Readonly<{ kind: "source-tonic" | "target-tonic" }>
  | Readonly<{ kind: "neutral"; sourceDegree: ScaleDegree; targetDegree: ScaleDegree }>
  | Readonly<{ kind: "turning-point" | "consolidation"; targetDegree: ScaleDegree }>;

export type StructuralTetradChain = Readonly<{
  degrees: readonly ScaleDegree[];
  edges: readonly Readonly<{
    from: ScaleDegree;
    to: ScaleDegree;
    commonTones: readonly number[];
  }>[];
}>;

export type StructuralFrame = Readonly<{
  role: StructuralFrameRole;
  expectedSupport: readonly number[];
  voices: readonly HarmonyVoice[];
}>;

export type StructuralModulationResult = Readonly<{
  id: string;
  ordinal: number;
  rank: number;
  percentile: number;
  neutralLabel: string;
  turningLabel: string;
  structuralScore: number;
  realizationScore: number;
  fitCost: ExactRational;
  modulator: Readonly<{ translation: number; orientation: "preserving" | "reversing"; order: number }>;
  source: StructuralTonality;
  target: StructuralTonality;
  cadence: Readonly<{
    degrees: readonly ScaleDegree[];
    chordSupports: readonly (readonly number[])[];
    properSubsetFibers: readonly Readonly<{ degrees: readonly ScaleDegree[]; fiberSize: number }>[];
  }>;
  tetradChain: StructuralTetradChain | null;
  quantum: Readonly<{
    seed: readonly number[];
    pitchClasses: readonly number[];
    targetIntersection: readonly number[];
    pivots: readonly Readonly<{ degree: ScaleDegree; support: readonly number[] }>[];
  }>;
  neutralPreparation: readonly Readonly<{ sourceDegree: ScaleDegree; targetDegree: ScaleDegree }>[];
  turningPoint: ScaleDegree;
  frames: readonly StructuralFrame[];
  structuralProbes: readonly StructuralProbeObservation<StructuralProbeName>[];
  realizationProbes: readonly StructuralProbeObservation<StructuralRealizationProbeName>[];
}>;

export type StructuralTonality = Readonly<{
  tonic: number;
  arity: "TriadicCover" | "TetradicCover";
  scale: readonly number[];
}>;

export type StructuralModulationSearch = Readonly<{
  id: string;
  title: string;
  description: string;
  bpm: number;
  candidatePoolSize: number;
  frontierSize: number;
  results: readonly [
    StructuralModulationResult,
    StructuralModulationResult,
    StructuralModulationResult,
    StructuralModulationResult,
    StructuralModulationResult,
    StructuralModulationResult,
    StructuralModulationResult,
    StructuralModulationResult,
  ];
}>;

export type StructuralModulationCorpus = Readonly<{
  schemaVersion: 1;
  domain: "structural-modulation";
  theory: Readonly<{
    cadence: string;
    modulation: string;
    quantum: string;
    stages: readonly ["neutral-preparation", "turning-point", "target-consolidation"];
    source: string;
  }>;
  searches: readonly [StructuralModulationSearch, StructuralModulationSearch];
}>;

export type StructuralCorpusParseResult =
  | Readonly<{ ok: true; value: StructuralModulationCorpus }>
  | Readonly<{ ok: false; errors: readonly string[] }>;

const MAJOR_SCALE_OFFSETS = [0, 2, 4, 5, 7, 9, 11] as const;
const sortedUnique = (values: readonly number[]): number[] => [...new Set(values)].sort((a, b) => a - b);
const sameNumbers = (first: readonly number[], second: readonly number[]): boolean =>
  first.length === second.length && first.every((value, index) => value === second[index]);
const canonicalPitchSets = (sets: readonly (readonly number[])[]): string[] =>
  sets.map((set) => sortedUnique(set).join(",")).sort();
const samePitchSets = (first: readonly (readonly number[])[], second: readonly (readonly number[])[]): boolean => {
  const left = canonicalPitchSets(first);
  const right = canonicalPitchSets(second);
  return left.length === right.length && left.every((value, index) => value === right[index]);
};
const majorScale = (tonic: number): number[] => sortedUnique(MAJOR_SCALE_OFFSETS.map((offset) => (tonic + offset) % 12));
const degreeSupport = (tonality: StructuralTonality, degree: ScaleDegree): number[] => {
  const degreeIndex = DEGREES.indexOf(degree);
  const chordSize = tonality.arity === "TriadicCover" ? 3 : 4;
  return sortedUnique(
    Array.from({ length: chordSize }, (_, chordIndex) =>
      (tonality.tonic + MAJOR_SCALE_OFFSETS[(degreeIndex + chordIndex * 2) % 7]) % 12,
    ),
  );
};
const applyModulator = (pitch: number, translation: number, orientation: "preserving" | "reversing"): number =>
  ((orientation === "preserving" ? pitch : -pitch) + translation + 24) % 12;

const parsePitchSet = (value: unknown, path: string, errors: string[]): readonly number[] | undefined => {
  if (!Array.isArray(value) || value.length === 0) return addError(errors, path, "expected a non-empty pitch-class set");
  const parsed = value.map((item, index) => parseInteger(item, `${path}[${index}]`, errors));
  if (parsed.some((item) => item === undefined)) return undefined;
  const pitches = parsed as number[];
  if (pitches.some((pitch) => pitch < 0 || pitch > 11)) return addError(errors, path, "pitch classes must be in [0,11]");
  const canonical = sortedUnique(pitches);
  if (!sameNumbers(canonical, pitches)) return addError(errors, path, "pitch set must be sorted and duplicate-free");
  return pitches;
};

const parseDegreeList = (
  value: unknown,
  path: string,
  errors: string[],
  allowEmpty = false,
): readonly ScaleDegree[] | undefined => {
  if (!Array.isArray(value) || (!allowEmpty && value.length === 0)) return addError(errors, path, "expected a degree list");
  const parsed = value.map((item, index) => parseEnum(item, DEGREES, `${path}[${index}]`, errors));
  if (parsed.some((item) => item === undefined)) return undefined;
  const degrees = parsed as ScaleDegree[];
  if (new Set(degrees).size !== degrees.length) return addError(errors, path, "degrees must be unique");
  return degrees;
};

const parseVoiceRole = (value: unknown, path: string, errors: string[]): HarmonyVoiceRole | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a voice-role object");
  const kind = parseString(value.kind, `${path}.kind`, errors);
  if (kind === undefined) return undefined;
  if (kind === "numbered") {
    const index = parseNonNegativeInteger(value.index, `${path}.index`, errors);
    return index === undefined ? undefined : { kind, index };
  }
  if (["unlabelled", "bass", "tenor", "alto", "soprano"].includes(kind)) {
    return { kind } as HarmonyVoiceRole;
  }
  return addError(errors, `${path}.kind`, "unknown voice role");
};

const parseVoices = (value: unknown, path: string, errors: string[]): readonly HarmonyVoice[] | undefined => {
  if (!Array.isArray(value) || value.length === 0 || value.length > MAX_BROWSER_MIDI_VOICES) {
    return addError(errors, path, `expected 1-${MAX_BROWSER_MIDI_VOICES} voices`);
  }
  const voices = value.map((item, index) => {
    const itemPath = `${path}[${index}]`;
    if (!isRecord(item)) return addError(errors, itemPath, "expected a voice object");
    const id = parseNonNegativeInteger(item.id, `${itemPath}.id`, errors);
    const midi = parseInteger(item.midi, `${itemPath}.midi`, errors);
    const role = parseVoiceRole(item.role, `${itemPath}.role`, errors);
    if (id === undefined || midi === undefined || role === undefined) return undefined;
    if (midi < 0 || midi > 127) return addError(errors, `${itemPath}.midi`, "must be valid MIDI");
    return { id, midi, role } satisfies HarmonyVoice;
  });
  if (voices.some((voice) => voice === undefined)) return undefined;
  const checked = voices as HarmonyVoice[];
  if (new Set(checked.map((voice) => voice.id)).size !== checked.length) return addError(errors, path, "voice IDs must be unique");
  return checked;
};

const parseFrameRole = (value: unknown, path: string, errors: string[]): StructuralFrameRole | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a frame-role object");
  const kind = parseString(value.kind, `${path}.kind`, errors);
  if (kind === "source-tonic" || kind === "target-tonic") return { kind };
  if (kind === "neutral") {
    const sourceDegree = parseEnum(value.sourceDegree, DEGREES, `${path}.sourceDegree`, errors);
    const targetDegree = parseEnum(value.targetDegree, DEGREES, `${path}.targetDegree`, errors);
    return sourceDegree && targetDegree ? { kind, sourceDegree, targetDegree } : undefined;
  }
  if (kind === "turning-point" || kind === "consolidation") {
    const targetDegree = parseEnum(value.targetDegree, DEGREES, `${path}.targetDegree`, errors);
    return targetDegree ? { kind, targetDegree } : undefined;
  }
  return addError(errors, `${path}.kind`, "unknown structural stage");
};

const parseFrame = (value: unknown, path: string, errors: string[]): StructuralFrame | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a frame object");
  const role = parseFrameRole(value.role, `${path}.role`, errors);
  const expectedSupport = parsePitchSet(value.expectedSupport, `${path}.expectedSupport`, errors);
  const voices = parseVoices(value.voices, `${path}.voices`, errors);
  if (!role || !expectedSupport || !voices) return undefined;
  const actualSupport = sortedUnique(voices.map((voice) => ((voice.midi % 12) + 12) % 12));
  if (!sameNumbers(actualSupport, expectedSupport)) addError(errors, path, "voice support does not realize expected support");
  return { role, expectedSupport, voices };
};

const parseTetradChain = (
  value: unknown,
  path: string,
  errors: string[],
): StructuralTetradChain | null | undefined => {
  if (value === null) return null;
  if (!isRecord(value)) return addError(errors, path, "expected a tetrad-chain object or null");
  const degrees = parseDegreeList(value.degrees, `${path}.degrees`, errors);
  const edges = Array.isArray(value.edges)
    ? value.edges.map((edge, index) => {
        const edgePath = `${path}.edges[${index}]`;
        if (!isRecord(edge)) return addError(errors, edgePath, "expected a tetrad-chain edge");
        const from = parseEnum(edge.from, DEGREES, `${edgePath}.from`, errors);
        const to = parseEnum(edge.to, DEGREES, `${edgePath}.to`, errors);
        const commonTones = parsePitchSet(edge.commonTones, `${edgePath}.commonTones`, errors);
        return from && to && commonTones ? { from, to, commonTones } : undefined;
      })
    : undefined;
  if (!edges) addError(errors, `${path}.edges`, "expected a tetrad-chain edge list");
  return degrees && edges?.every(Boolean)
    ? { degrees, edges: edges as NonNullable<(typeof edges)[number]>[] }
    : undefined;
};

const parseAnswer = (value: unknown, path: string, errors: string[]): StructuralProbeAnswer | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a probe answer");
  if (value.kind === "count") {
    const count = parseNonNegativeInteger(value.value, `${path}.value`, errors);
    return count === undefined ? undefined : { kind: "count", value: count };
  }
  if (value.kind === "magnitude") {
    const magnitude = parseRational(value.value, `${path}.value`, errors);
    return magnitude === undefined ? undefined : { kind: "magnitude", value: magnitude };
  }
  return addError(errors, `${path}.kind`, "expected count or magnitude");
};

const parseProbeSet = <const Names extends readonly string[]>(
  value: unknown,
  expected: Names,
  path: string,
  errors: string[],
): readonly StructuralProbeObservation<Names[number]>[] | undefined => {
  if (!Array.isArray(value) || value.length !== expected.length) return addError(errors, path, `expected ${expected.length} probes`);
  const parsed = value.map((item, index) => {
    const itemPath = `${path}[${index}]`;
    if (!isRecord(item)) return addError(errors, itemPath, "expected a probe observation");
    const probe = parseEnum(item.probe, expected, `${itemPath}.probe`, errors);
    const answer = parseAnswer(item.answer, `${itemPath}.answer`, errors);
    return probe && answer ? { probe, answer } : undefined;
  });
  if (parsed.some((item) => item === undefined)) return undefined;
  const observations = parsed as StructuralProbeObservation<Names[number]>[];
  if (new Set(observations.map(({ probe }) => probe)).size !== expected.length) addError(errors, path, "probe names must be exhaustive and unique");
  return observations;
};

const parseTonality = (value: unknown, path: string, errors: string[]): StructuralTonality | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a tonality object");
  const tonic = parseInteger(value.tonic, `${path}.tonic`, errors);
  const arity = parseEnum(
    value.arity,
    ["TriadicCover", "TetradicCover"] as const,
    `${path}.arity`,
    errors,
  );
  const scale = parsePitchSet(value.scale, `${path}.scale`, errors);
  if (tonic === undefined || arity === undefined || !scale) return undefined;
  if (tonic < 0 || tonic > 11 || !sameNumbers(scale, majorScale(tonic))) addError(errors, path, "invalid major-scale tonality");
  return { tonic, arity, scale };
};

const parseResult = (value: unknown, path: string, errors: string[]): StructuralModulationResult | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a result object");
  const id = parseString(value.id, `${path}.id`, errors);
  const ordinal = parsePositiveInteger(value.ordinal, `${path}.ordinal`, errors);
  const rank = parsePositiveInteger(value.rank, `${path}.rank`, errors);
  const percentile = parseFiniteNumber(value.percentile, `${path}.percentile`, errors);
  const neutralLabel = parseString(value.neutralLabel, `${path}.neutralLabel`, errors);
  const turningLabel = parseString(value.turningLabel, `${path}.turningLabel`, errors);
  const structuralScore = parseFiniteNumber(value.structuralScore, `${path}.structuralScore`, errors);
  const realizationScore = parseFiniteNumber(value.realizationScore, `${path}.realizationScore`, errors);
  const fitCost = parseRational(value.fitCost, `${path}.fitCost`, errors);
  const source = parseTonality(value.source, `${path}.source`, errors);
  const target = parseTonality(value.target, `${path}.target`, errors);

  const modulatorValue = value.modulator;
  let modulator: StructuralModulationResult["modulator"] | undefined;
  if (!isRecord(modulatorValue)) addError(errors, `${path}.modulator`, "expected a modulator object");
  else {
    const translation = parseInteger(modulatorValue.translation, `${path}.modulator.translation`, errors);
    const orientation = parseEnum(modulatorValue.orientation, ORIENTATIONS, `${path}.modulator.orientation`, errors);
    const order = parsePositiveInteger(modulatorValue.order, `${path}.modulator.order`, errors);
    if (translation !== undefined && orientation && order !== undefined) modulator = { translation, orientation, order };
  }

  const cadenceValue = value.cadence;
  let cadence: StructuralModulationResult["cadence"] | undefined;
  if (!isRecord(cadenceValue)) addError(errors, `${path}.cadence`, "expected a cadence object");
  else {
    const degrees = parseDegreeList(cadenceValue.degrees, `${path}.cadence.degrees`, errors);
    const supports = Array.isArray(cadenceValue.chordSupports)
      ? cadenceValue.chordSupports.map((support, index) => parsePitchSet(support, `${path}.cadence.chordSupports[${index}]`, errors))
      : undefined;
    if (!supports) addError(errors, `${path}.cadence.chordSupports`, "expected chord supports");
    const fibers = Array.isArray(cadenceValue.properSubsetFibers)
      ? cadenceValue.properSubsetFibers.map((fiber, index) => {
          const fiberPath = `${path}.cadence.properSubsetFibers[${index}]`;
          if (!isRecord(fiber)) return addError(errors, fiberPath, "expected a fiber object");
          const subset = parseDegreeList(fiber.degrees, `${fiberPath}.degrees`, errors, true);
          const fiberSize = parsePositiveInteger(fiber.fiberSize, `${fiberPath}.fiberSize`, errors);
          return subset && fiberSize !== undefined ? { degrees: subset, fiberSize } : undefined;
        })
      : undefined;
    if (!fibers) addError(errors, `${path}.cadence.properSubsetFibers`, "expected proper-subset fibers");
    if (degrees && supports && supports.every(Boolean) && fibers && fibers.every(Boolean)) {
      cadence = {
        degrees,
        chordSupports: supports as unknown as readonly (readonly number[])[],
        properSubsetFibers: fibers as NonNullable<(typeof fibers)[number]>[],
      };
    }
  }

  const tetradChain = parseTetradChain(value.tetradChain, `${path}.tetradChain`, errors);

  const quantumValue = value.quantum;
  let quantum: StructuralModulationResult["quantum"] | undefined;
  if (!isRecord(quantumValue)) addError(errors, `${path}.quantum`, "expected a quantum object");
  else {
    const seed = parsePitchSet(quantumValue.seed, `${path}.quantum.seed`, errors);
    const pitchClasses = parsePitchSet(quantumValue.pitchClasses, `${path}.quantum.pitchClasses`, errors);
    const targetIntersection = parsePitchSet(quantumValue.targetIntersection, `${path}.quantum.targetIntersection`, errors);
    const pivots = Array.isArray(quantumValue.pivots)
      ? quantumValue.pivots.map((pivot, index) => {
          const pivotPath = `${path}.quantum.pivots[${index}]`;
          if (!isRecord(pivot)) return addError(errors, pivotPath, "expected a pivot object");
          const degree = parseEnum(pivot.degree, DEGREES, `${pivotPath}.degree`, errors);
          const support = parsePitchSet(pivot.support, `${pivotPath}.support`, errors);
          return degree && support ? { degree, support } : undefined;
        })
      : undefined;
    if (!pivots) addError(errors, `${path}.quantum.pivots`, "expected pivots");
    if (seed && pitchClasses && targetIntersection && pivots && pivots.every(Boolean)) {
      quantum = { seed, pitchClasses, targetIntersection, pivots: pivots as NonNullable<(typeof pivots)[number]>[] };
    }
  }

  const neutralPreparation = Array.isArray(value.neutralPreparation)
    ? value.neutralPreparation.map((neutral, index) => {
        const neutralPath = `${path}.neutralPreparation[${index}]`;
        if (!isRecord(neutral)) return addError(errors, neutralPath, "expected a neutral reading");
        const sourceDegree = parseEnum(neutral.sourceDegree, DEGREES, `${neutralPath}.sourceDegree`, errors);
        const targetDegree = parseEnum(neutral.targetDegree, DEGREES, `${neutralPath}.targetDegree`, errors);
        return sourceDegree && targetDegree ? { sourceDegree, targetDegree } : undefined;
      })
    : undefined;
  if (!neutralPreparation || neutralPreparation.length < 1 || neutralPreparation.length > 3) addError(errors, `${path}.neutralPreparation`, "expected one to three neutral chords");
  const turningPoint = parseEnum(value.turningPoint, DEGREES, `${path}.turningPoint`, errors);
  const frames = Array.isArray(value.frames)
    ? value.frames.map((frame, index) => parseFrame(frame, `${path}.frames[${index}]`, errors))
    : undefined;
  if (!frames || ![5, 6, 7].includes(frames.length)) addError(errors, `${path}.frames`, "expected five to seven staged frames");
  const structuralProbes = parseProbeSet(value.structuralProbes, STRUCTURAL_PROBES, `${path}.structuralProbes`, errors);
  const realizationProbes = parseProbeSet(value.realizationProbes, REALIZATION_PROBES, `${path}.realizationProbes`, errors);

  if (
    !id || ordinal === undefined || rank === undefined || percentile === undefined || !neutralLabel || !turningLabel ||
    structuralScore === undefined || realizationScore === undefined || !fitCost || !source || !target || !modulator || !cadence || tetradChain === undefined || !quantum ||
    !neutralPreparation || neutralPreparation.some((item) => item === undefined) || !turningPoint || !frames || frames.some((item) => item === undefined) ||
    !structuralProbes || !realizationProbes
  ) return undefined;

  const checkedFrames = frames as StructuralFrame[];
  const checkedNeutrals = neutralPreparation as { sourceDegree: ScaleDegree; targetDegree: ScaleDegree }[];
  if (percentile < 0 || percentile > 1) addError(errors, `${path}.percentile`, "must be in [0,1]");
  if (source.tonic !== 0 || target.tonic !== 7) addError(errors, path, "expected C-major to G-major");
  if (modulator.translation !== 11 || modulator.orientation !== "reversing" || modulator.order !== 2) addError(errors, `${path}.modulator`, "unexpected checked modulator");
  const expectedCadence = source.arity === "TriadicCover" ? "VII" : "V";
  if (source.arity !== target.arity || cadence.degrees.length !== 1 || cadence.degrees[0] !== expectedCadence) {
    addError(errors, `${path}.cadence`, `expected minimal ${expectedCadence} cadence for ${source.arity}`);
  }
  if (source.arity === "TriadicCover" && tetradChain !== null) addError(errors, `${path}.tetradChain`, "triadic candidate cannot carry a tetrad chain");
  if (source.arity === "TetradicCover" && tetradChain === null) addError(errors, `${path}.tetradChain`, "tetradic candidate requires a tetrad chain");
  if (tetradChain) {
    if (new Set(tetradChain.degrees).size !== cadence.degrees.length || !cadence.degrees.every((degree) => tetradChain.degrees.includes(degree))) {
      addError(errors, `${path}.tetradChain.degrees`, "chain must order exactly the cadential set");
    }
    if (tetradChain.edges.length !== tetradChain.degrees.length - 1 || !tetradChain.edges.every((edge, index) => edge.from === tetradChain.degrees[index] && edge.to === tetradChain.degrees[index + 1])) {
      addError(errors, `${path}.tetradChain.edges`, "edges must connect adjacent chain degrees");
    }
  }
  const expectedCadenceSupports = cadence.degrees.map((degree) => degreeSupport(target, degree));
  if (!samePitchSets(cadence.chordSupports, expectedCadenceSupports)) addError(errors, `${path}.cadence.chordSupports`, "supports do not realize target cadential degrees");
  const seedFromCadence = sortedUnique(cadence.chordSupports.flat());
  let derivedClosure = seedFromCadence;
  for (;;) {
    const expanded = sortedUnique([...derivedClosure, ...derivedClosure.map((pitch) => applyModulator(pitch, modulator.translation, modulator.orientation))]);
    if (sameNumbers(expanded, derivedClosure)) break;
    derivedClosure = expanded;
  }
  if (!sameNumbers(seedFromCadence, quantum.seed) || !sameNumbers(derivedClosure, quantum.pitchClasses)) addError(errors, `${path}.quantum`, "quantum is not the least invariant cadence closure");
  const derivedIntersection = target.scale.filter((pitch) => quantum.pitchClasses.includes(pitch));
  if (!sameNumbers(derivedIntersection, quantum.targetIntersection)) addError(errors, `${path}.quantum.targetIntersection`, "does not equal target intersection");
  if (!quantum.pivots.every(({ degree, support }) => sameNumbers(support, degreeSupport(target, degree)) && support.every((pitch) => quantum.targetIntersection.includes(pitch)))) addError(errors, `${path}.quantum.pivots`, "pivot is not a target degree contained in the target intersection");
  if (turningLabel !== turningPoint || !quantum.pivots.some(({ degree }) => degree === turningPoint)) addError(errors, `${path}.turningPoint`, "turning point is not quantum-derived");
  const kinds = checkedFrames.map(({ role }) => role.kind);
  const expectedKinds = ["source-tonic", ...checkedNeutrals.map(() => "neutral"), "turning-point", "consolidation", "target-tonic"];
  if (kinds.join("|") !== expectedKinds.join("|")) addError(errors, `${path}.frames`, "stages are out of order");
  const expectedFrameSupports = [
    degreeSupport(source, "I"),
    ...checkedNeutrals.map(({ sourceDegree, targetDegree }, index) => {
      const sourceSupport = degreeSupport(source, sourceDegree);
      const targetSupport = degreeSupport(target, targetDegree);
      if (!sameNumbers(sourceSupport, targetSupport)) addError(errors, `${path}.neutralPreparation[${index}]`, "neutral reading is not a shared chord");
      return sourceSupport;
    }),
    degreeSupport(target, turningPoint),
    ...cadence.degrees.map((degree) => degreeSupport(target, degree)),
    degreeSupport(target, "I"),
  ];
  if (expectedFrameSupports.length !== checkedFrames.length || !checkedFrames.every((frame, index) => sameNumbers(frame.expectedSupport, expectedFrameSupports[index]))) {
    addError(errors, `${path}.frames`, "frame supports do not realize the checked staged plan");
  }
  if (expectedFrameSupports.some((support, index) => index > 0 && sameNumbers(expectedFrameSupports[index - 1], support))) {
    addError(errors, `${path}.frames`, "adjacent measures must introduce different harmonic support");
  }

  return {
    id, ordinal, rank, percentile, neutralLabel, turningLabel, structuralScore, realizationScore, fitCost,
    modulator, source, target, cadence, tetradChain, quantum, neutralPreparation: checkedNeutrals, turningPoint,
    frames: checkedFrames, structuralProbes, realizationProbes,
  };
};

export const parseStructuralModulationCorpus = (value: unknown): StructuralCorpusParseResult => {
  const errors: string[] = [];
  if (!isRecord(value)) return { ok: false, errors: ["$: expected a corpus object"] };
  if (value.schemaVersion !== 1) addError(errors, "$.schemaVersion", "expected 1");
  if (value.domain !== "structural-modulation") addError(errors, "$.domain", "expected structural-modulation");
  const theoryValue = value.theory;
  let theory: StructuralModulationCorpus["theory"] | undefined;
  if (!isRecord(theoryValue)) addError(errors, "$.theory", "expected theory metadata");
  else {
    const cadence = parseString(theoryValue.cadence, "$.theory.cadence", errors);
    const modulation = parseString(theoryValue.modulation, "$.theory.modulation", errors);
    const quantum = parseString(theoryValue.quantum, "$.theory.quantum", errors);
    const source = parseString(theoryValue.source, "$.theory.source", errors);
    const stages = theoryValue.stages;
    if (cadence && modulation && quantum && source && Array.isArray(stages) && stages.join("|") === "neutral-preparation|turning-point|target-consolidation") {
      theory = { cadence, modulation, quantum, source, stages: ["neutral-preparation", "turning-point", "target-consolidation"] };
    } else if (!Array.isArray(stages)) addError(errors, "$.theory.stages", "expected three stages");
  }
  const searches = value.searches;
  const parsedSearches: StructuralModulationSearch[] = [];
  if (!Array.isArray(searches) || searches.length !== 2) addError(errors, "$.searches", "expected triadic and tetradic searches");
  else searches.forEach((search, searchIndex) => {
    const searchPath = `$.searches[${searchIndex}]`;
    if (!isRecord(search)) { addError(errors, searchPath, "expected a search object"); return; }
    const id = parseString(search.id, `${searchPath}.id`, errors);
    const title = parseString(search.title, `${searchPath}.title`, errors);
    const description = parseString(search.description, `${searchPath}.description`, errors);
    const bpm = parsePositiveInteger(search.bpm, `${searchPath}.bpm`, errors);
    const candidatePoolSize = parsePositiveInteger(search.candidatePoolSize, `${searchPath}.candidatePoolSize`, errors);
    const frontierSize = parsePositiveInteger(search.frontierSize, `${searchPath}.frontierSize`, errors);
    const results = Array.isArray(search.results)
      ? search.results.map((result, index) => parseResult(result, `${searchPath}.results[${index}]`, errors))
      : undefined;
    if (!results || results.length !== 8) addError(errors, `${searchPath}.results`, "expected eight strata");
    if (id && title && description && bpm !== undefined && candidatePoolSize !== undefined && frontierSize !== undefined && results?.length === 8 && results.every(Boolean)) {
      const checked = results as StructuralModulationResult[];
      if (!checked.every((result, index) => result.ordinal === index + 1)) addError(errors, `${searchPath}.results`, "ordinals must be 1-8");
      if (!checked.every((result, index) => index === 0 || checked[index - 1].rank < result.rank)) addError(errors, `${searchPath}.results`, "ranks must increase");
      const expectedPool = checked[0].source.arity === "TriadicCover" ? 60 : 10;
      if (candidatePoolSize !== expectedPool || frontierSize > candidatePoolSize) addError(errors, searchPath, "invalid pool/frontier evidence");
      parsedSearches.push({ id, title, description, bpm, candidatePoolSize, frontierSize, results: checked as unknown as StructuralModulationSearch["results"] });
    }
  });
  if (new Set(parsedSearches.map(({ id }) => id)).size !== parsedSearches.length) addError(errors, "$.searches", "search IDs must be unique");
  return errors.length === 0 && theory && parsedSearches.length === 2
    ? { ok: true, value: { schemaVersion: 1, domain: "structural-modulation", theory, searches: parsedSearches as unknown as StructuralModulationCorpus["searches"] } }
    : { ok: false, errors };
};

const parsed = parseStructuralModulationCorpus(rawCorpus);
if (!parsed.ok) throw new Error(`Invalid structural modulation corpus:\n${parsed.errors.join("\n")}`);
export const structuralModulationCorpus = parsed.value;
