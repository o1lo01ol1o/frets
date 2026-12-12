import {
  addError,
  isRecord,
  parseEnum,
  parseFiniteNumber,
  parseIntegerText,
  parseNonNegativeInteger,
  parsePositiveInteger,
  parseString,
  wireFNV64Attestation,
} from "./boundaryParsing";

const ORIENTATIONS = ["preserving", "reversing"] as const;
const DEGREES = ["DegreeI", "DegreeII", "DegreeIII", "DegreeIV", "DegreeV", "DegreeVI", "DegreeVII"] as const;
const ORIGIN_KINDS = [
  "canonical-generated",
  "checked-triadic-quantum-baseline",
  "checked-tetradic-quantum-baseline",
  "chromatic-random-control",
  "circle-of-fifths-control",
  "sequential-transposition-control",
  "elaborate-rule-control",
] as const;
const EXPECTED_RANKS = [1, 2, 3, 4, 5, 6, 7, 8, 16, 32, 48, 64, 80, 96, 112, 128] as const;
const EXPECTED_SEEDS = [0, 1, 2, 3, 4, 5, 6, 7] as const;
const CANDIDATE_SPACE_CARDINALITY = 11674495218679758432n;
const EXPECTED_RESULT_ATTESTATIONS: readonly string[] = [
  "bbcdf0e6ae9f6cb6", "b32c5fd539178a50", "de16ab6e9f8248b1", "f831d033e2ad1942",
  "b3115b4b1bbb457e", "93ff4e9826c1838f", "e8b34d4ee16fb6eb", "2b5b6817f26db8a5",
  "edc8c0d66abc84c0", "f802b340a1852c83", "a32ebb6d016a0901", "8fe5fae0ec3e2740",
  "7661bcf91ae027d4", "453455d026d6e8bf", "66c5875274029096", "fe9b8a79c9618806",
];
export const LEARNABLE_OBSERVER_FINGERPRINT =
  "learnable-novelty-v2;architecture=4x-affine-preactnorm-elu;prng=System.Random.StdGen@random-1.2.1.3;drawOrder=layer-major-row-major-weights-then-bias;initialization=uniform[-1,1]/sqrt(fan-in);frozenMapGoldenFNV64=30ba4e212477f37f;width=24;ridge=0.1;eta=1.0;featureEpsilon=1.0e-8;preActEpsilon=1.0e-5;seeds=[0,1,2,3,4,5,6,7]";
export const LEARNABLE_RELATION_FINGERPRINT =
  "learnable-modulation-context2-next1-quantum-summary-v1;input=previous12,current12,present1;output=next12,any1,affine24,quantum-union12,quantum-intersection12,distinct-affine-count1;orbit=T12;pathLength=6;samples=48;sigmaY=1";

export type LearnableOriginKind = (typeof ORIGIN_KINDS)[number];
export type LearnableDegree = (typeof DEGREES)[number];
export type LearnableChord = Readonly<{ pitchClasses: readonly number[]; cardinality: number }>;
export type LearnableQuantumAssociation = Readonly<{
  affine: Readonly<{ orientation: (typeof ORIENTATIONS)[number]; translation: number }>;
  cadenceDegrees: readonly LearnableDegree[];
  quantumPitchClasses: readonly number[];
  sourceDegree: LearnableDegree;
  sourceSupport: readonly number[];
  targetPivotDegree: LearnableDegree;
  targetPivotSupport: readonly number[];
}>;
export type LearnableTransition = Readonly<{
  sourceIndex: number;
  targetIndex: number;
  source: LearnableChord;
  target: LearnableChord;
  quantumAssociationCount: number;
  quantumAssociations: readonly LearnableQuantumAssociation[];
}>;
export type LearnableEstimateMember = Readonly<{
  seed: number;
  learnableBits: number;
  residualMeanSquare: number;
  constantFeatureCount: number;
  singularValues: readonly number[];
}>;
export type LearnableModulationResult = Readonly<{
  id: string;
  ordinal: number;
  rank: number;
  percentile: number;
  origin: Readonly<{ kind: LearnableOriginKind; candidateIndex: bigint | null }>;
  meanLearnableBits: number;
  stdLearnableBits: number;
  meanResidualSquare: number;
  ensemble: readonly LearnableEstimateMember[];
  path: Readonly<{ chords: readonly LearnableChord[]; transitions: readonly LearnableTransition[] }>;
}>;
export type LearnableExperiment = Readonly<{
  bpm: number;
  durationBeatsPerChord: 1;
  selectedRanks: readonly number[];
}>;
export type LearnableModulationCorpus = Readonly<{
  schemaVersion: 1;
  domain: "learnable-novelty-modulation";
  observerFingerprint: string;
  relationFingerprint: string;
  experiment: LearnableExperiment;
  candidatePoolSize: 128;
  results: readonly LearnableModulationResult[];
}>;
export type LearnableCorpusParseResult =
  | Readonly<{ ok: true; value: LearnableModulationCorpus }>
  | Readonly<{ ok: false; errors: readonly string[] }>;

const sortedUnique = (values: readonly number[]): number[] => [...new Set(values)].sort((a, b) => a - b);
const sameNumbers = (left: readonly number[], right: readonly number[]): boolean =>
  left.length === right.length && left.every((value, index) => value === right[index]);
const sameChord = (left: LearnableChord, right: LearnableChord): boolean =>
  sameNumbers(left.pitchClasses, right.pitchClasses);
const finiteNonNegative = (value: unknown, path: string, errors: string[]): number | undefined => {
  const parsed = parseFiniteNumber(value, path, errors);
  if (parsed === undefined) return undefined;
  return parsed >= 0 ? parsed : addError(errors, path, "expected a non-negative number");
};
const within = (actual: number, expected: number, tolerance = 1e-9): boolean =>
  Number.isFinite(actual) && Number.isFinite(expected) &&
  Math.abs(actual - expected) <= tolerance * Math.max(1, Math.abs(expected));
const stableMean = (values: readonly number[]): number =>
  values.reduce((sum, value) => sum + value / values.length, 0);
const stablePopulationStd = (values: readonly number[], valueMean: number): number => {
  const scale = Math.max(0, ...values.map((value) => Math.abs(value - valueMean)));
  if (scale === 0) return 0;
  return scale * Math.sqrt(stableMean(values.map((value) => ((value - valueMean) / scale) ** 2)));
};
const expectExactKeys = (
  value: Record<string, unknown>,
  expected: readonly string[],
  path: string,
  errors: string[],
): void => {
  const actual = Object.keys(value).sort();
  const canonicalExpected = [...expected].sort();
  if (actual.length !== canonicalExpected.length || actual.some((key, index) => key !== canonicalExpected[index])) {
    addError(errors, path, `expected exactly the keys ${canonicalExpected.join(", ")}`);
  }
};

export const learnableWireResultAttestation = wireFNV64Attestation;

const parsePitchSet = (
  value: unknown,
  path: string,
  errors: string[],
  minimumCardinality = 1,
  maximumCardinality = 12,
): readonly number[] | undefined => {
  if (!Array.isArray(value)) return addError(errors, path, "expected a pitch-class array");
  const pitches = value.map((item, index) => parseNonNegativeInteger(item, `${path}[${index}]`, errors));
  if (pitches.some((pitch) => pitch === undefined)) return undefined;
  const checked = pitches as number[];
  if (checked.length < minimumCardinality || checked.length > maximumCardinality) {
    return addError(errors, path, `expected ${minimumCardinality}-${maximumCardinality} pitch classes`);
  }
  if (checked.some((pitch) => pitch > 11)) return addError(errors, path, "pitch classes must lie in [0,11]");
  if (!sameNumbers(checked, sortedUnique(checked))) return addError(errors, path, "pitch classes must be sorted and duplicate-free");
  return checked;
};

const parseChord = (value: unknown, path: string, errors: string[]): LearnableChord | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a chord object");
  const pitchClasses = parsePitchSet(value.pitchClasses, `${path}.pitchClasses`, errors, 3, 5);
  const cardinality = parsePositiveInteger(value.cardinality, `${path}.cardinality`, errors);
  if (!pitchClasses || cardinality === undefined) return undefined;
  if (cardinality !== pitchClasses.length) addError(errors, `${path}.cardinality`, "must equal pitch-class count");
  return { pitchClasses, cardinality };
};

const parseDegreeList = (value: unknown, path: string, errors: string[]): readonly LearnableDegree[] | undefined => {
  if (!Array.isArray(value) || value.length === 0) return addError(errors, path, "expected a non-empty degree list");
  const parsed = value.map((item, index) => parseEnum(item, DEGREES, `${path}[${index}]`, errors));
  if (parsed.some((degree) => degree === undefined)) return undefined;
  const checked = parsed as LearnableDegree[];
  if (new Set(checked).size !== checked.length) addError(errors, path, "cadence degrees must be unique");
  return checked;
};

const applyAffine = (pitch: number, translation: number, orientation: (typeof ORIENTATIONS)[number]): number =>
  ((orientation === "preserving" ? pitch : -pitch) + translation + 24) % 12;

const parseAssociation = (
  value: unknown,
  path: string,
  errors: string[],
  source: LearnableChord,
  target: LearnableChord,
): LearnableQuantumAssociation | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a quantum-association object");
  let affine: LearnableQuantumAssociation["affine"] | undefined;
  if (!isRecord(value.affine)) addError(errors, `${path}.affine`, "expected an affine object");
  else {
    const orientation = parseEnum(value.affine.orientation, ORIENTATIONS, `${path}.affine.orientation`, errors);
    const translation = parseNonNegativeInteger(value.affine.translation, `${path}.affine.translation`, errors);
    if (orientation && translation !== undefined) {
      if (translation > 11) addError(errors, `${path}.affine.translation`, "must lie in [0,11]");
      affine = { orientation, translation };
    }
  }
  const cadenceDegrees = parseDegreeList(value.cadenceDegrees, `${path}.cadenceDegrees`, errors);
  const quantumPitchClasses = parsePitchSet(value.quantumPitchClasses, `${path}.quantumPitchClasses`, errors);
  const sourceDegree = parseEnum(value.sourceDegree, DEGREES, `${path}.sourceDegree`, errors);
  const sourceSupport = parsePitchSet(value.sourceSupport, `${path}.sourceSupport`, errors, 3, 5);
  const targetPivotDegree = parseEnum(value.targetPivotDegree, DEGREES, `${path}.targetPivotDegree`, errors);
  const targetPivotSupport = parsePitchSet(value.targetPivotSupport, `${path}.targetPivotSupport`, errors, 3, 5);
  if (!affine || !cadenceDegrees || !quantumPitchClasses || !sourceDegree || !sourceSupport || !targetPivotDegree || !targetPivotSupport) return undefined;
  if (!sameNumbers(sourceSupport, source.pitchClasses)) addError(errors, `${path}.sourceSupport`, "must equal transition source support");
  if (!sameNumbers(targetPivotSupport, target.pitchClasses)) addError(errors, `${path}.targetPivotSupport`, "must equal transition target support");
  if (!sourceSupport.every((pitch) => quantumPitchClasses.includes(pitch))) addError(errors, path, "source containment witness is false");
  if (!targetPivotSupport.every((pitch) => quantumPitchClasses.includes(pitch))) addError(errors, path, "target pivot is outside the quantum");
  const image = sortedUnique(quantumPitchClasses.map((pitch) => applyAffine(pitch, affine.translation, affine.orientation)));
  if (!sameNumbers(image, quantumPitchClasses)) addError(errors, path, "quantum is not invariant under its affine map");
  return { affine, cadenceDegrees, quantumPitchClasses, sourceDegree, sourceSupport, targetPivotDegree, targetPivotSupport };
};

const parseTransition = (
  value: unknown,
  path: string,
  errors: string[],
  expectedIndex: number,
  chords: readonly LearnableChord[],
): LearnableTransition | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a transition object");
  const sourceIndex = parseNonNegativeInteger(value.sourceIndex, `${path}.sourceIndex`, errors);
  const targetIndex = parsePositiveInteger(value.targetIndex, `${path}.targetIndex`, errors);
  const source = parseChord(value.source, `${path}.source`, errors);
  const target = parseChord(value.target, `${path}.target`, errors);
  const count = parseNonNegativeInteger(value.quantumAssociationCount, `${path}.quantumAssociationCount`, errors);
  if (sourceIndex === undefined || targetIndex === undefined || !source || !target || count === undefined) return undefined;
  const associations = Array.isArray(value.quantumAssociations)
    ? value.quantumAssociations.map((association, index) => parseAssociation(association, `${path}.quantumAssociations[${index}]`, errors, source, target))
    : undefined;
  if (!associations) return addError(errors, `${path}.quantumAssociations`, "expected an association array");
  if (associations.some((association) => association === undefined)) return undefined;
  const checkedAssociations = associations as LearnableQuantumAssociation[];
  if (sourceIndex !== expectedIndex || targetIndex !== expectedIndex + 1) addError(errors, path, "transition indices must connect adjacent chords");
  if (count !== checkedAssociations.length) addError(errors, `${path}.quantumAssociationCount`, "must equal association-array length");
  const associationCodes = checkedAssociations.map((association) => JSON.stringify(association));
  if (new Set(associationCodes).size !== associationCodes.length) addError(errors, `${path}.quantumAssociations`, "exact witnesses must be unique");
  const expectedSource = chords[expectedIndex];
  const expectedTarget = chords[expectedIndex + 1];
  if (!expectedSource || !expectedTarget || !sameChord(source, expectedSource) || !sameChord(target, expectedTarget)) addError(errors, path, "transition endpoints must equal path chords");
  return { sourceIndex, targetIndex, source, target, quantumAssociationCount: count, quantumAssociations: checkedAssociations };
};

const parseMember = (value: unknown, path: string, errors: string[], expectedSeed: number): LearnableEstimateMember | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected an ensemble member");
  const seed = parseNonNegativeInteger(value.seed, `${path}.seed`, errors);
  const learnableBits = finiteNonNegative(value.learnableBits, `${path}.learnableBits`, errors);
  const residualMeanSquare = finiteNonNegative(value.residualMeanSquare, `${path}.residualMeanSquare`, errors);
  const constantFeatureCount = parseNonNegativeInteger(value.constantFeatureCount, `${path}.constantFeatureCount`, errors);
  const singularValues = Array.isArray(value.singularValues)
    ? value.singularValues.map((item, index) => finiteNonNegative(item, `${path}.singularValues[${index}]`, errors))
    : undefined;
  if (seed === undefined || learnableBits === undefined || residualMeanSquare === undefined || constantFeatureCount === undefined || !singularValues || singularValues.some((item) => item === undefined)) return undefined;
  const checkedSingularValues = singularValues as number[];
  if (seed !== expectedSeed) addError(errors, `${path}.seed`, `expected seed ${expectedSeed}`);
  if (constantFeatureCount > 24) addError(errors, `${path}.constantFeatureCount`, "cannot exceed feature width 24");
  if (checkedSingularValues.length !== 24 || checkedSingularValues.some((item, index) => index > 0 && item > checkedSingularValues[index - 1]! + 1e-12)) addError(errors, `${path}.singularValues`, "expected exactly 24 descending singular values");
  const derivedBits = checkedSingularValues.reduce(
    (sum, singularValue) => sum + Math.log2(Math.hypot(1, singularValue)),
    0,
  );
  if (!within(learnableBits, derivedBits)) addError(errors, `${path}.learnableBits`, "does not equal spectral singular-value score");
  return { seed, learnableBits, residualMeanSquare, constantFeatureCount, singularValues: checkedSingularValues };
};

const compareNumberArrays = (left: readonly number[], right: readonly number[]): number => {
  const length = Math.min(left.length, right.length);
  for (let index = 0; index < length; index += 1) {
    const difference = left[index]! - right[index]!;
    if (difference !== 0) return difference;
  }
  return left.length - right.length;
};
const comparePaths = (left: readonly LearnableChord[], right: readonly LearnableChord[]): number => {
  for (let index = 0; index < left.length; index += 1) {
    const comparison = compareNumberArrays(left[index]!.pitchClasses, right[index]!.pitchClasses);
    if (comparison !== 0) return comparison;
  }
  return left.length - right.length;
};
const transposePath = (chords: readonly LearnableChord[], amount: number): LearnableChord[] =>
  chords.map((chord) => ({ ...chord, pitchClasses: sortedUnique(chord.pitchClasses.map((pitch) => (pitch + amount) % 12)) }));

const parseResult = (value: unknown, path: string, errors: string[], expectedOrdinal: number): LearnableModulationResult | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a result object");
  const id = parseString(value.id, `${path}.id`, errors);
  const ordinal = parsePositiveInteger(value.ordinal, `${path}.ordinal`, errors);
  const rank = parsePositiveInteger(value.rank, `${path}.rank`, errors);
  const percentile = parseFiniteNumber(value.percentile, `${path}.percentile`, errors);
  const meanLearnableBits = finiteNonNegative(value.meanLearnableBits, `${path}.meanLearnableBits`, errors);
  const stdLearnableBits = finiteNonNegative(value.stdLearnableBits, `${path}.stdLearnableBits`, errors);
  const meanResidualSquare = finiteNonNegative(value.meanResidualSquare, `${path}.meanResidualSquare`, errors);
  let origin: LearnableModulationResult["origin"] | undefined;
  if (!isRecord(value.origin)) addError(errors, `${path}.origin`, "expected an origin object");
  else {
    const kind = parseEnum(value.origin.kind, ORIGIN_KINDS, `${path}.origin.kind`, errors);
    if (kind === "canonical-generated") {
      const candidateIndex = parseIntegerText(value.origin.candidateIndex, `${path}.origin.candidateIndex`, errors);
      if (candidateIndex !== undefined) {
        if (candidateIndex < 0n || candidateIndex >= CANDIDATE_SPACE_CARDINALITY) addError(errors, `${path}.origin.candidateIndex`, "outside canonical candidate space");
        origin = { kind, candidateIndex };
      }
    } else if (kind) {
      if ("candidateIndex" in value.origin) addError(errors, `${path}.origin.candidateIndex`, "only generated candidates carry an index");
      origin = { kind, candidateIndex: null };
    }
  }
  let chords: LearnableChord[] | undefined;
  let transitions: LearnableTransition[] | undefined;
  if (!isRecord(value.path)) addError(errors, `${path}.path`, "expected a path object");
  else {
    chords = Array.isArray(value.path.chords)
      ? value.path.chords.map((chord, index) => parseChord(chord, `${path}.path.chords[${index}]`, errors)).filter((chord): chord is LearnableChord => chord !== undefined)
      : undefined;
    if (!chords || chords.length !== 6) addError(errors, `${path}.path.chords`, "expected exactly six checked chords");
    if (chords?.some((chord, index) => index > 0 && sameChord(chord, chords![index - 1]!))) addError(errors, `${path}.path.chords`, "adjacent supports must differ");
    if (chords?.length === 6 && Array.isArray(value.path.transitions)) {
      const transitionChords = chords;
      transitions = value.path.transitions
        .map((transition, index) => parseTransition(transition, `${path}.path.transitions[${index}]`, errors, index, transitionChords))
        .filter((transition): transition is LearnableTransition => transition !== undefined);
    }
    if (!transitions || transitions.length !== 5) addError(errors, `${path}.path.transitions`, "expected exactly five checked transitions");
  }
  const ensemble = Array.isArray(value.ensemble)
    ? value.ensemble.map((member, index) => parseMember(member, `${path}.ensemble[${index}]`, errors, EXPECTED_SEEDS[index] ?? -1)).filter((member): member is LearnableEstimateMember => member !== undefined)
    : undefined;
  if (!ensemble || ensemble.length !== EXPECTED_SEEDS.length) addError(errors, `${path}.ensemble`, "expected the fixed eight-seed ensemble");
  if (!id || ordinal === undefined || rank === undefined || percentile === undefined || !origin || meanLearnableBits === undefined || stdLearnableBits === undefined || meanResidualSquare === undefined || !chords || chords.length !== 6 || !transitions || transitions.length !== 5 || !ensemble || ensemble.length !== 8) return undefined;
  if (id !== `learnable-modulation-result-${expectedOrdinal}` || ordinal !== expectedOrdinal) addError(errors, path, "result ID and ordinal must be canonical");
  if (rank !== EXPECTED_RANKS[expectedOrdinal - 1]) addError(errors, `${path}.rank`, "does not match fixed listening stratum");
  const expectedPercentile = (rank - 1) / 127;
  if (percentile < 0 || percentile > 1 || !within(percentile, expectedPercentile)) addError(errors, `${path}.percentile`, "does not match rank in the 128-candidate pool");
  const memberMean = stableMean(ensemble.map((member) => member.learnableBits));
  const memberResidualMean = stableMean(ensemble.map((member) => member.residualMeanSquare));
  const memberStd = stablePopulationStd(ensemble.map((member) => member.learnableBits), memberMean);
  if (!within(meanLearnableBits, memberMean) || !within(stdLearnableBits, memberStd) || !within(meanResidualSquare, memberResidualMean)) addError(errors, path, "ensemble aggregates do not match members");
  if ([...Array(12).keys()].some((amount) => comparePaths(chords!, transposePath(chords!, amount)) > 0)) addError(errors, `${path}.path.chords`, "path is not the T12-canonical representative");
  return { id, ordinal, rank, percentile, origin, meanLearnableBits, stdLearnableBits, meanResidualSquare, ensemble, path: { chords, transitions } };
};

export const parseLearnableModulationCorpus = (value: unknown): LearnableCorpusParseResult => {
  const errors: string[] = [];
  if (!isRecord(value)) return { ok: false, errors: ["$: expected a corpus object"] };
  expectExactKeys(
    value,
    ["schemaVersion", "domain", "observerFingerprint", "relationFingerprint", "experiment", "candidatePoolSize", "results"],
    "$",
    errors,
  );
  const observerFingerprint = parseString(value.observerFingerprint, "$.observerFingerprint", errors);
  const relationFingerprint = parseString(value.relationFingerprint, "$.relationFingerprint", errors);
  const candidatePoolSize = parsePositiveInteger(value.candidatePoolSize, "$.candidatePoolSize", errors);
  if (value.schemaVersion !== 1) addError(errors, "$.schemaVersion", "expected schema version 1");
  if (value.domain !== "learnable-novelty-modulation") addError(errors, "$.domain", "unexpected corpus domain");
  if (observerFingerprint !== LEARNABLE_OBSERVER_FINGERPRINT) addError(errors, "$.observerFingerprint", "mixed or unknown observer architecture");
  if (relationFingerprint !== LEARNABLE_RELATION_FINGERPRINT) addError(errors, "$.relationFingerprint", "mixed or unknown musical relation");
  if (candidatePoolSize !== 128) addError(errors, "$.candidatePoolSize", "expected fixed 128-candidate cohort");
  let experiment: LearnableExperiment | undefined;
  if (!isRecord(value.experiment)) addError(errors, "$.experiment", "expected experiment metadata");
  else {
    expectExactKeys(
      value.experiment,
      [
        "bpm", "candidatePoolTargetSize", "candidateQuotient", "candidateSpaceCardinality",
        "chordCardinalityMaximum", "chordCardinalityMinimum", "durationBeatsPerChord",
        "inputDimension", "noAdjacentDuplicateSupport", "outputDimension", "pathLength",
        "ranking", "relationOrbit", "residualRole", "samplesPerCandidate", "selectedRanks", "targetUnit",
      ],
      "$.experiment",
      errors,
    );
    const bpm = parsePositiveInteger(value.experiment.bpm, "$.experiment.bpm", errors);
    const space = parseIntegerText(value.experiment.candidateSpaceCardinality, "$.experiment.candidateSpaceCardinality", errors);
    const selectedRanks = Array.isArray(value.experiment.selectedRanks)
      ? value.experiment.selectedRanks.map((item, index) => parsePositiveInteger(item, `$.experiment.selectedRanks[${index}]`, errors))
      : undefined;
    const exactMetadata =
      value.experiment.pathLength === 6 && value.experiment.chordCardinalityMinimum === 3 &&
      value.experiment.chordCardinalityMaximum === 5 && value.experiment.noAdjacentDuplicateSupport === true &&
      value.experiment.candidatePoolTargetSize === 128 && value.experiment.candidateQuotient === "T12-canonical-path" &&
      value.experiment.relationOrbit === "T12" && value.experiment.samplesPerCandidate === 48 &&
      value.experiment.inputDimension === 25 && value.experiment.outputDimension === 62 &&
      value.experiment.targetUnit === 1 && value.experiment.ranking === "descending-mean-learnable-bits" &&
      value.experiment.residualRole === "diagnostic-only" && value.experiment.durationBeatsPerChord === 1;
    if (!exactMetadata) addError(errors, "$.experiment", "experiment parameters do not match the versioned cohort");
    if (space !== CANDIDATE_SPACE_CARDINALITY) addError(errors, "$.experiment.candidateSpaceCardinality", "unexpected candidate space");
    if (bpm !== 72) addError(errors, "$.experiment.bpm", "schema v1 fixes the generated tempo at 72 BPM");
    if (!selectedRanks || !sameNumbers(selectedRanks.filter((rank): rank is number => rank !== undefined), EXPECTED_RANKS)) addError(errors, "$.experiment.selectedRanks", "unexpected listening strata");
    if (bpm !== undefined) experiment = { bpm, durationBeatsPerChord: 1, selectedRanks: [...EXPECTED_RANKS] };
  }
  if (Array.isArray(value.results) && EXPECTED_RESULT_ATTESTATIONS.length === 16) {
    value.results.forEach((result, index) => {
      if (learnableWireResultAttestation(result) !== EXPECTED_RESULT_ATTESTATIONS[index]) {
        addError(errors, `$.results[${index}]`, "does not match the schema-v1 Haskell result attestation");
      }
    });
  }
  const results = Array.isArray(value.results)
    ? value.results.map((result, index) => parseResult(result, `$.results[${index}]`, errors, index + 1)).filter((result): result is LearnableModulationResult => result !== undefined)
    : undefined;
  if (!results || results.length !== EXPECTED_RANKS.length) addError(errors, "$.results", "expected exactly sixteen listening results");
  if (results) {
    if (new Set(results.map((result) => result.id)).size !== results.length) addError(errors, "$.results", "result IDs must be unique");
    const pathCodes = results.map((result) => result.path.chords.map((chord) => chord.pitchClasses.join(",")).join("|"));
    if (new Set(pathCodes).size !== pathCodes.length) addError(errors, "$.results", "selected pitch-class paths must be unique");
    if (results.some((result, index) => index > 0 && result.meanLearnableBits > results[index - 1]!.meanLearnableBits + 1e-12)) addError(errors, "$.results", "results must descend by mean learnable bits");
  }
  if (errors.length > 0 || !observerFingerprint || !relationFingerprint || !experiment || !results || results.length !== 16) return { ok: false, errors };
  return {
    ok: true,
    value: {
      schemaVersion: 1,
      domain: "learnable-novelty-modulation",
      observerFingerprint,
      relationFingerprint,
      experiment,
      candidatePoolSize: 128,
      results,
    },
  };
};
