import {
  addError,
  fnv64BytesAttestation,
  isRecord,
  parseFiniteNumber,
  parseNonNegativeInteger,
  parsePositiveInteger,
  parseString,
  wireFNV64Attestation,
  type UnknownRecord,
} from "./boundaryParsing";

const ARM_KINDS = ["bayesian-optimization", "equal-budget-random"] as const;
const PRIMARY_SEEDS = [0, 1, 2, 3, 4, 5, 6, 7] as const;
const HELD_OUT_SEEDS = [100, 101, 102, 103, 104, 105, 106, 107] as const;
const CANDIDATE_SPACE_CARDINALITY = 60053455107231565069965846799872n;
const MAJOR_STEPS = [0, 2, 4, 5, 7, 9, 11] as const;

export const TEN_CHORD_OBSERVER_FINGERPRINT =
  "learnable-novelty-v2;architecture=4x-affine-preactnorm-elu;prng=System.Random.StdGen@random-1.2.1.3;drawOrder=layer-major-row-major-weights-then-bias;initialization=uniform[-1,1]/sqrt(fan-in);frozenMapGoldenFNV64=30ba4e212477f37f;width=24;ridge=0.1;eta=1.0;featureEpsilon=1.0e-8;preActEpsilon=1.0e-5;seeds=[0,1,2,3,4,5,6,7]";
export const TEN_CHORD_HELD_OUT_OBSERVER_FINGERPRINT =
  "learnable-novelty-v2;architecture=4x-affine-preactnorm-elu;prng=System.Random.StdGen@random-1.2.1.3;drawOrder=layer-major-row-major-weights-then-bias;initialization=uniform[-1,1]/sqrt(fan-in);frozenMapGoldenFNV64=ca7bcb21b2746eaf;width=24;ridge=0.1;eta=1.0;featureEpsilon=1.0e-8;preActEpsilon=1.0e-5;seeds=[100,101,102,103,104,105,106,107]";
export const TEN_CHORD_RELATION_FINGERPRINT =
  "unconstrained-ten-chord-context2-next-chord-v1;input=previous12,current12,present1;output=next12;orbit=T12;pathLength=10;samples=96;sigmaY=1";
export const TEN_CHORD_SAMPLER_FINGERPRINT =
  "ten-chord-raw-mixed-radix-v1;universe=1507;adjacent-radix=1506;sample=quadratic-lcg-6364136223846793005-1442695040888963407;quotient=T12-first-admitted";
export const TEN_CHORD_CHART_FINGERPRINT =
  "latent-diatonic-viterbi-v2;frames=12x7;majorSteps=0,2,4,5,7,9,11;stacks=3,4,5;emission=symmetric-difference;hold=0;change=2;tie=whole-path-lexicographic;tonic=private-gauge-relative-offset-and-motion;residual=local-tonic-relative;features=signed-fnv1a64-128bins-main-context2;intercept=1;l2-token-scale";
export const TEN_CHORD_SEARCH_FINGERPRINT =
  "finite-cohort-diatonic-bo-v1;pool=1024;initial=64;budgetPerArm=256;finalistsPerArm=16;batch=1;acquisition=ucb;kappa=2.0;acquisitionTie=ascending-replay-index;ranking=descending-primary-mean-then-ascending-replay-index;primarySeeds=0-7;heldOutSeeds=100-107-heldout-does-not-rerank;chart=latent-diatonic-viterbi-v2;frames=12x7;majorSteps=0,2,4,5,7,9,11;stacks=3,4,5;emission=symmetric-difference;hold=0;change=2;tie=whole-path-lexicographic;tonic=private-gauge-relative-offset-and-motion;residual=local-tonic-relative;features=signed-fnv1a64-128bins-main-context2;intercept=1;l2-token-scale;surrogate=bayesian-linear-ucb-v1;factor=augmented-qr-triangular-solves;priorPrecision=1.0;modelDiscrepancyVariance=0.25;explicitInverse=false;random=same-cohort-same-initial-same-budget";

const EXPECTED_TRACE_ATTESTATIONS: Readonly<Record<TenChordArmKind, string>> = {
  "bayesian-optimization": "52ce0b3834cb2f44",
  "equal-budget-random": "f4761aa197ad526c",
};
const EXPECTED_RESULT_ATTESTATIONS: Readonly<Record<TenChordArmKind, readonly string[]>> = {
  "bayesian-optimization": [
    "392444bca747925c", "838297ed92552a3d", "2f361babd20db372", "635152023bbe6629",
    "39da89b838d2468a", "93e2c7b6838630eb", "eff44abf004dee7c", "420a68e700fc979b",
    "afa9e102f256cabd", "7edc02e3317b1cc0", "32768d6093a5ea5a", "6c15569a7ccc54a3",
    "70ae83ef0667f4a1", "5c6702dadfa6bc03", "7154eb9962a990d0", "779cd1dc168ceabb",
  ],
  "equal-budget-random": [
    "0a32b4b903c72bcc", "2fbd22cab5a7d68a", "838297ed92552a3d", "8364238b5827d65b",
    "6222c66f6ca4c837", "af632b4b5e763492", "635152023bbe6629", "f64e32e74902aee7",
    "af65b38e2f3b31b6", "07340b8bef358742", "0280db741ef8e88c", "ddc1ce7f216d0994",
    "212fcccb486f65d3", "420a68e700fc979b", "59e76625dd8e3a48", "afa9e102f256cabd",
  ],
};

export type TenChordArmKind = (typeof ARM_KINDS)[number];
export type TenChord = Readonly<{ cardinality: number; pitchClasses: readonly number[] }>;
export type TenChordEstimateMember = Readonly<{
  seed: number;
  learnableBits: number;
  residualMeanSquare: number;
  constantFeatureCount: number;
  singularValues: readonly number[];
}>;
export type TenChordEstimate = Readonly<{
  meanLearnableBits: number;
  stdLearnableBits: number;
  meanResidualSquare: number;
  ensemble: readonly TenChordEstimateMember[];
}>;
export type TenChordHeldOutEstimate = TenChordEstimate & Readonly<{
  observerFingerprint: string;
  relationFingerprint: string;
}>;
export type TenChordLatentStep = Readonly<{
  tonicOffsetFromFirst: number;
  tonicMotionFromPrevious: number;
  modeRotation: number;
  degree: number;
  stackSize: number;
  emissionDistance: number;
  localResidual: readonly number[];
}>;
export type TenChordResult = TenChordEstimate & Readonly<{
  candidateIndex: bigint;
  candidateIndexText: string;
  canonicalPathId: string;
  path: Readonly<{ chords: readonly TenChord[] }>;
  heldOut: TenChordHeldOutEstimate;
  latentAnalysis: Readonly<{ cost: number; steps: readonly TenChordLatentStep[] }>;
}>;
export type TenChordTrace = Readonly<{
  acquisition: number | null;
  arm: TenChordArmKind;
  candidateIndex: bigint;
  candidateIndexText: string;
  canonicalPathId: string;
  iteration: number;
  observedMeanLearnableBits: number;
  predictedMean: number | null;
  predictedStandardDeviation: number | null;
}>;
export type TenChordArm = Readonly<{
  kind: TenChordArmKind;
  results: readonly TenChordResult[];
  trace: readonly TenChordTrace[];
}>;
export type UnconstrainedTenChordCorpus = Readonly<{
  schemaVersion: 1;
  domain: "unconstrained-ten-chord-diatonic-bo";
  experiment: Readonly<{ bpm: 72; durationBeatsPerChord: 1 }>;
  initialRankCorrelation: number;
  boBeatRandomAtEqualBudget: boolean;
  provenance: Readonly<{
    license: string;
    paper: string;
    referenceUrl: string;
    referenceCommit: string;
    implementation: string;
    commercialUseClaim: false;
  }>;
  arms: readonly [TenChordArm, TenChordArm];
}>;
export type UnconstrainedTenChordParseResult =
  | Readonly<{ ok: true; value: UnconstrainedTenChordCorpus }>
  | Readonly<{ ok: false; errors: readonly string[] }>;

const expectExactKeys = (
  value: UnknownRecord,
  keys: readonly string[],
  path: string,
  errors: string[],
): void => {
  const actual = Object.keys(value).sort();
  const expected = [...keys].sort();
  if (actual.length !== expected.length || actual.some((key, index) => key !== expected[index])) {
    addError(errors, path, `expected exactly the keys ${expected.join(", ")}`);
  }
};

const within = (actual: number, expected: number, tolerance = 1e-9): boolean =>
  Number.isFinite(actual) && Number.isFinite(expected) &&
  Math.abs(actual - expected) <= tolerance * Math.max(1, Math.abs(expected));
const stableMean = (values: readonly number[]): number =>
  values.reduce((sum, value) => sum + value / values.length, 0);
const stablePopulationStd = (values: readonly number[], mean: number): number => {
  const scale = Math.max(0, ...values.map((value) => Math.abs(value - mean)));
  if (scale === 0) return 0;
  return scale * Math.sqrt(stableMean(values.map((value) => ((value - mean) / scale) ** 2)));
};
const parseNonNegativeFinite = (value: unknown, path: string, errors: string[]): number | undefined => {
  const parsed = parseFiniteNumber(value, path, errors);
  if (parsed === undefined) return undefined;
  return parsed >= 0 ? parsed : addError(errors, path, "expected a non-negative number");
};
const parseBoundedInteger = (
  value: unknown,
  minimum: number,
  maximum: number,
  path: string,
  errors: string[],
): number | undefined => {
  const parsed = parseNonNegativeInteger(value, path, errors);
  if (parsed === undefined) return undefined;
  return parsed >= minimum && parsed <= maximum
    ? parsed
    : addError(errors, path, `expected an integer in [${minimum},${maximum}]`);
};
const sameNumbers = (left: readonly number[], right: readonly number[]): boolean =>
  left.length === right.length && left.every((value, index) => value === right[index]);
const compareNumberArrays = (left: readonly number[], right: readonly number[]): number => {
  for (let index = 0; index < Math.min(left.length, right.length); index += 1) {
    const difference = left[index]! - right[index]!;
    if (difference !== 0) return difference;
  }
  return left.length - right.length;
};
const comparePaths = (left: readonly TenChord[], right: readonly TenChord[]): number => {
  for (let index = 0; index < Math.min(left.length, right.length); index += 1) {
    const difference = compareNumberArrays(left[index]!.pitchClasses, right[index]!.pitchClasses);
    if (difference !== 0) return difference;
  }
  return left.length - right.length;
};
const transposePath = (chords: readonly TenChord[], amount: number): TenChord[] =>
  chords.map((chord) => ({
    ...chord,
    pitchClasses: chord.pitchClasses.map((pitch) => (pitch + amount) % 12).sort((a, b) => a - b),
  }));

const parseCandidateIndex = (value: unknown, path: string, errors: string[]): { value: bigint; text: string } | undefined => {
  if (typeof value !== "string" || !/^(0|[1-9]\d*)$/.test(value)) {
    return addError(errors, path, "expected a canonical non-negative decimal bigint");
  }
  try {
    const parsed = BigInt(value);
    if (parsed >= CANDIDATE_SPACE_CARDINALITY) {
      return addError(errors, path, "outside the exact raw ten-chord candidate space");
    }
    return { value: parsed, text: value };
  } catch {
    return addError(errors, path, "invalid candidate bigint");
  }
};

const canonicalPathId = (chords: readonly TenChord[]): string => {
  const bytes = chords.flatMap((chord) => [chord.pitchClasses.length, ...chord.pitchClasses]);
  return `ten-path-fnv64-${fnv64BytesAttestation(Uint8Array.from(bytes))}`;
};
const parseCanonicalPathId = (value: unknown, path: string, errors: string[]): string | undefined => {
  const parsed = parseString(value, path, errors);
  if (parsed === undefined) return undefined;
  return /^ten-path-fnv64-[0-9a-f]{16}$/.test(parsed)
    ? parsed
    : addError(errors, path, "expected a canonical ten-path FNV64 identifier");
};

const parseChord = (value: unknown, path: string, errors: string[]): TenChord | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a chord object");
  expectExactKeys(value, ["cardinality", "pitchClasses"], path, errors);
  const cardinality = parseBoundedInteger(value.cardinality, 3, 5, `${path}.cardinality`, errors);
  if (!Array.isArray(value.pitchClasses)) return addError(errors, `${path}.pitchClasses`, "expected a pitch-class array");
  const parsed = value.pitchClasses.map((pitch, index) =>
    parseBoundedInteger(pitch, 0, 11, `${path}.pitchClasses[${index}]`, errors));
  if (parsed.some((pitch) => pitch === undefined) || cardinality === undefined) return undefined;
  const pitchClasses = parsed as number[];
  if (pitchClasses.length !== cardinality) addError(errors, path, "cardinality must equal pitch-class count");
  const sortedUnique = [...new Set(pitchClasses)].sort((a, b) => a - b);
  if (!sameNumbers(pitchClasses, sortedUnique)) addError(errors, `${path}.pitchClasses`, "must be sorted and duplicate-free");
  return { cardinality, pitchClasses };
};

const parseMember = (
  value: unknown,
  path: string,
  expectedSeed: number,
  errors: string[],
): TenChordEstimateMember | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected an ensemble member");
  expectExactKeys(value, ["constantFeatureCount", "learnableBits", "residualMeanSquare", "seed", "singularValues"], path, errors);
  const seed = parseNonNegativeInteger(value.seed, `${path}.seed`, errors);
  const learnableBits = parseNonNegativeFinite(value.learnableBits, `${path}.learnableBits`, errors);
  const residualMeanSquare = parseNonNegativeFinite(value.residualMeanSquare, `${path}.residualMeanSquare`, errors);
  const constantFeatureCount = parseNonNegativeInteger(value.constantFeatureCount, `${path}.constantFeatureCount`, errors);
  const singularValues = Array.isArray(value.singularValues)
    ? value.singularValues.map((item, index) => parseNonNegativeFinite(item, `${path}.singularValues[${index}]`, errors))
    : undefined;
  if (seed === undefined || learnableBits === undefined || residualMeanSquare === undefined ||
      constantFeatureCount === undefined || !singularValues || singularValues.some((item) => item === undefined)) return undefined;
  const checkedSingularValues = singularValues as number[];
  if (seed !== expectedSeed) addError(errors, `${path}.seed`, `expected seed ${expectedSeed}`);
  if (constantFeatureCount > 24) addError(errors, `${path}.constantFeatureCount`, "cannot exceed observer width 24");
  if (checkedSingularValues.length !== 12) addError(errors, `${path}.singularValues`, "expected output-rank spectrum of length 12");
  if (checkedSingularValues.some((item, index) => index > 0 && item > checkedSingularValues[index - 1]! + 1e-12)) {
    addError(errors, `${path}.singularValues`, "must descend");
  }
  const spectralScore = checkedSingularValues.reduce((sum, singularValue) =>
    sum + Math.log2(Math.hypot(1, singularValue)), 0);
  if (!within(learnableBits, spectralScore)) addError(errors, `${path}.learnableBits`, "does not equal the singular-value spectral score");
  return { seed, learnableBits, residualMeanSquare, constantFeatureCount, singularValues: checkedSingularValues };
};

const parseEstimate = (
  value: UnknownRecord,
  path: string,
  seeds: readonly number[],
  errors: string[],
): TenChordEstimate | undefined => {
  const meanLearnableBits = parseNonNegativeFinite(value.meanLearnableBits, `${path}.meanLearnableBits`, errors);
  const stdLearnableBits = parseNonNegativeFinite(value.stdLearnableBits, `${path}.stdLearnableBits`, errors);
  const meanResidualSquare = parseNonNegativeFinite(value.meanResidualSquare, `${path}.meanResidualSquare`, errors);
  const ensemble = Array.isArray(value.ensemble)
    ? value.ensemble.map((member, index) => parseMember(member, `${path}.ensemble[${index}]`, seeds[index] ?? -1, errors))
    : undefined;
  if (!ensemble || ensemble.some((member) => member === undefined) || ensemble.length !== seeds.length ||
      meanLearnableBits === undefined || stdLearnableBits === undefined || meanResidualSquare === undefined) {
    if (!ensemble || ensemble.length !== seeds.length) addError(errors, `${path}.ensemble`, `expected exactly ${seeds.length} fixed-seed members`);
    return undefined;
  }
  const checked = ensemble as TenChordEstimateMember[];
  const derivedMean = stableMean(checked.map((member) => member.learnableBits));
  const derivedStd = stablePopulationStd(checked.map((member) => member.learnableBits), derivedMean);
  const derivedResidual = stableMean(checked.map((member) => member.residualMeanSquare));
  if (!within(meanLearnableBits, derivedMean) || !within(stdLearnableBits, derivedStd) || !within(meanResidualSquare, derivedResidual)) {
    addError(errors, path, "stable ensemble aggregates do not match members");
  }
  return { meanLearnableBits, stdLearnableBits, meanResidualSquare, ensemble: checked };
};

const scaleDegree = (mode: number, degree: number): number =>
  (MAJOR_STEPS[(mode + degree) % 7]! - MAJOR_STEPS[mode]! + 12) % 12;
const latentMatchesPrivateFirstTonic = (
  chords: readonly TenChord[],
  steps: readonly TenChordLatentStep[],
  firstTonic: number,
): boolean => steps.every((step, index) => {
  const tonic = (firstTonic + step.tonicOffsetFromFirst) % 12;
  const actual = new Set(chords[index]!.pitchClasses.map((pitch) => (pitch - tonic + 12) % 12));
  const base = new Set([...Array(step.stackSize).keys()].map((offset) =>
    scaleDegree(step.modeRotation, (step.degree + 2 * offset) % 7)));
  const residual = [...Array(12).keys()].map((pitch) =>
    (actual.has(pitch) ? 1 : 0) - (base.has(pitch) ? 1 : 0));
  return sameNumbers(residual, step.localResidual);
});

const parseLatentStep = (value: unknown, path: string, errors: string[]): TenChordLatentStep | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a latent optimizer step");
  expectExactKeys(value, [
    "degree", "emissionDistance", "localResidual", "modeRotation", "stackSize",
    "tonicMotionFromPrevious", "tonicOffsetFromFirst",
  ], path, errors);
  const tonicOffsetFromFirst = parseBoundedInteger(value.tonicOffsetFromFirst, 0, 11, `${path}.tonicOffsetFromFirst`, errors);
  const tonicMotionFromPrevious = parseBoundedInteger(value.tonicMotionFromPrevious, 0, 11, `${path}.tonicMotionFromPrevious`, errors);
  const modeRotation = parseBoundedInteger(value.modeRotation, 0, 6, `${path}.modeRotation`, errors);
  const degree = parseBoundedInteger(value.degree, 0, 6, `${path}.degree`, errors);
  const stackSize = parseBoundedInteger(value.stackSize, 3, 5, `${path}.stackSize`, errors);
  const emissionDistance = parseBoundedInteger(value.emissionDistance, 0, 10, `${path}.emissionDistance`, errors);
  const residual = Array.isArray(value.localResidual)
    ? value.localResidual.map((item, index) => {
      const parsed = parseFiniteNumber(item, `${path}.localResidual[${index}]`, errors);
      return parsed !== undefined && Number.isInteger(parsed) && parsed >= -1 && parsed <= 1
        ? parsed
        : parsed === undefined ? undefined : addError(errors, `${path}.localResidual[${index}]`, "expected -1, 0, or 1");
    })
    : undefined;
  if (!residual || residual.some((item) => item === undefined) || residual.length !== 12) {
    addError(errors, `${path}.localResidual`, "expected exactly twelve signed pitch-class residuals");
    return undefined;
  }
  if ([tonicOffsetFromFirst, tonicMotionFromPrevious, modeRotation, degree, stackSize, emissionDistance].some((item) => item === undefined)) return undefined;
  const checkedResidual = residual as number[];
  if (checkedResidual.reduce((sum, item) => sum + Math.abs(item), 0) !== emissionDistance) {
    addError(errors, path, "emission distance must equal residual symmetric-difference size");
  }
  return {
    tonicOffsetFromFirst: tonicOffsetFromFirst!, tonicMotionFromPrevious: tonicMotionFromPrevious!,
    modeRotation: modeRotation!, degree: degree!, stackSize: stackSize!,
    emissionDistance: emissionDistance!, localResidual: checkedResidual,
  };
};

const parseResult = (value: unknown, path: string, errors: string[]): TenChordResult | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a complete result object");
  expectExactKeys(value, [
    "candidateIndex", "canonicalPathId", "ensemble", "heldOut", "latentAnalysis",
    "meanLearnableBits", "meanResidualSquare", "path", "stdLearnableBits",
  ], path, errors);
  const candidate = parseCandidateIndex(value.candidateIndex, `${path}.candidateIndex`, errors);
  const canonicalId = parseCanonicalPathId(value.canonicalPathId, `${path}.canonicalPathId`, errors);
  const estimate = parseEstimate(value, path, PRIMARY_SEEDS, errors);

  let chords: TenChord[] | undefined;
  if (!isRecord(value.path)) addError(errors, `${path}.path`, "expected a path object");
  else {
    expectExactKeys(value.path, ["chords"], `${path}.path`, errors);
    if (Array.isArray(value.path.chords)) {
      const parsed = value.path.chords.map((chord, index) => parseChord(chord, `${path}.path.chords[${index}]`, errors));
      if (!parsed.some((chord) => chord === undefined)) chords = parsed as TenChord[];
    }
    if (!chords || chords.length !== 10) addError(errors, `${path}.path.chords`, "expected exactly ten checked chord supports");
  }
  if (chords?.some((chord, index) => index > 0 && sameNumbers(chord.pitchClasses, chords![index - 1]!.pitchClasses))) {
    addError(errors, `${path}.path.chords`, "adjacent supports must differ");
  }
  if (chords?.length === 10 && [...Array(12).keys()].some((amount) => comparePaths(chords!, transposePath(chords!, amount)) > 0)) {
    addError(errors, `${path}.path.chords`, "path is not the T12-canonical representative");
  }
  if (chords?.length === 10 && canonicalId && canonicalId !== canonicalPathId(chords)) {
    addError(errors, `${path}.canonicalPathId`, "does not equal the raw-byte FNV64 path identifier");
  }

  let heldOut: TenChordHeldOutEstimate | undefined;
  if (!isRecord(value.heldOut)) addError(errors, `${path}.heldOut`, "expected held-out diagnostic object");
  else {
    expectExactKeys(value.heldOut, [
      "ensemble", "meanLearnableBits", "meanResidualSquare", "observerFingerprint",
      "relationFingerprint", "stdLearnableBits",
    ], `${path}.heldOut`, errors);
    const heldEstimate = parseEstimate(value.heldOut, `${path}.heldOut`, HELD_OUT_SEEDS, errors);
    const observerFingerprint = parseString(value.heldOut.observerFingerprint, `${path}.heldOut.observerFingerprint`, errors);
    const relationFingerprint = parseString(value.heldOut.relationFingerprint, `${path}.heldOut.relationFingerprint`, errors);
    if (observerFingerprint !== TEN_CHORD_HELD_OUT_OBSERVER_FINGERPRINT) addError(errors, `${path}.heldOut.observerFingerprint`, "unexpected held-out seeds or observer");
    if (relationFingerprint !== TEN_CHORD_RELATION_FINGERPRINT) addError(errors, `${path}.heldOut.relationFingerprint`, "unexpected held-out relation");
    if (heldEstimate && observerFingerprint && relationFingerprint) heldOut = { ...heldEstimate, observerFingerprint, relationFingerprint };
  }

  let latentAnalysis: TenChordResult["latentAnalysis"] | undefined;
  if (!isRecord(value.latentAnalysis)) addError(errors, `${path}.latentAnalysis`, "expected latent optimizer analysis");
  else {
    expectExactKeys(value.latentAnalysis, ["cost", "steps"], `${path}.latentAnalysis`, errors);
    const cost = parseNonNegativeInteger(value.latentAnalysis.cost, `${path}.latentAnalysis.cost`, errors);
    const parsedSteps = Array.isArray(value.latentAnalysis.steps)
      ? value.latentAnalysis.steps.map((step, index) => parseLatentStep(step, `${path}.latentAnalysis.steps[${index}]`, errors))
      : undefined;
    if (!parsedSteps || parsedSteps.some((step) => step === undefined) || parsedSteps.length !== 10 || cost === undefined) {
      if (!parsedSteps || parsedSteps.length !== 10) addError(errors, `${path}.latentAnalysis.steps`, "expected ten optimizer-coordinate steps");
    } else {
      const steps = parsedSteps as TenChordLatentStep[];
      if (steps[0]!.tonicOffsetFromFirst !== 0 || steps[0]!.tonicMotionFromPrevious !== 0) {
        addError(errors, `${path}.latentAnalysis.steps[0]`, "the private tonic gauge must begin at relative zero");
      }
      steps.forEach((step, index) => {
        if (index > 0 && step.tonicOffsetFromFirst !==
            (steps[index - 1]!.tonicOffsetFromFirst + step.tonicMotionFromPrevious) % 12) {
          addError(errors, `${path}.latentAnalysis.steps[${index}]`, "relative tonic motion is inconsistent");
        }
      });
      const derivedCost = steps.reduce((sum, step, index) => sum + step.emissionDistance +
        (index > 0 && (step.tonicOffsetFromFirst !== steps[index - 1]!.tonicOffsetFromFirst ||
          step.modeRotation !== steps[index - 1]!.modeRotation) ? 2 : 0), 0);
      if (cost !== derivedCost) addError(errors, `${path}.latentAnalysis.cost`, "does not equal emission plus frame-change cost");
      if (chords?.length === 10 && ![...Array(12).keys()].some((firstTonic) =>
        latentMatchesPrivateFirstTonic(chords!, steps, firstTonic))) {
        addError(errors, `${path}.latentAnalysis.steps`, "local residuals do not match any private tonic gauge");
      }
      latentAnalysis = { cost, steps };
    }
  }

  if (!candidate || !canonicalId || !estimate || !chords || chords.length !== 10 || !heldOut || !latentAnalysis) return undefined;
  return {
    ...estimate,
    candidateIndex: candidate.value,
    candidateIndexText: candidate.text,
    canonicalPathId: canonicalId,
    path: { chords },
    heldOut,
    latentAnalysis,
  };
};

const parseNullableFinite = (value: unknown, path: string, errors: string[]): number | null | undefined =>
  value === null ? null : parseFiniteNumber(value, path, errors);

const parseTrace = (
  value: unknown,
  path: string,
  expectedArm: TenChordArmKind,
  expectedIteration: number,
  errors: string[],
): TenChordTrace | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a trace record");
  expectExactKeys(value, [
    "acquisition", "arm", "candidateIndex", "canonicalPathId", "iteration",
    "observedMeanLearnableBits", "predictedMean", "predictedStandardDeviation",
  ], path, errors);
  const candidate = parseCandidateIndex(value.candidateIndex, `${path}.candidateIndex`, errors);
  const canonicalId = parseCanonicalPathId(value.canonicalPathId, `${path}.canonicalPathId`, errors);
  const iteration = parseNonNegativeInteger(value.iteration, `${path}.iteration`, errors);
  const observed = parseNonNegativeFinite(value.observedMeanLearnableBits, `${path}.observedMeanLearnableBits`, errors);
  const acquisition = parseNullableFinite(value.acquisition, `${path}.acquisition`, errors);
  const predictedMean = parseNullableFinite(value.predictedMean, `${path}.predictedMean`, errors);
  const predictedStd = parseNullableFinite(value.predictedStandardDeviation, `${path}.predictedStandardDeviation`, errors);
  if (value.arm !== expectedArm) addError(errors, `${path}.arm`, `expected ${expectedArm}`);
  if (iteration !== expectedIteration) addError(errors, `${path}.iteration`, "trace iterations must be contiguous from zero");
  const isInitial = expectedIteration < 64;
  const expectsPrediction = expectedArm === "bayesian-optimization" && !isInitial;
  if (expectsPrediction) {
    if (acquisition === null || predictedMean === null || predictedStd === null ||
        acquisition === undefined || predictedMean === undefined || predictedStd === undefined) {
      addError(errors, path, "post-initial BO trace requires finite prediction fields");
    } else {
      if (predictedStd < 0) addError(errors, `${path}.predictedStandardDeviation`, "must be non-negative");
      if (!within(acquisition, predictedMean + 2 * predictedStd)) addError(errors, `${path}.acquisition`, "must equal mean + 2σ UCB");
    }
  } else if (acquisition !== null || predictedMean !== null || predictedStd !== null) {
    addError(errors, path, "initial and random trace predictions must be null");
  }
  if (!candidate || !canonicalId || iteration === undefined || observed === undefined ||
      acquisition === undefined || predictedMean === undefined || predictedStd === undefined) return undefined;
  return {
    acquisition, arm: expectedArm, candidateIndex: candidate.value, candidateIndexText: candidate.text,
    canonicalPathId: canonicalId, iteration, observedMeanLearnableBits: observed,
    predictedMean, predictedStandardDeviation: predictedStd,
  };
};

export const compareTenChordPrimaryRank = (
  left: Readonly<{ observedMeanLearnableBits: number; candidateIndex: bigint }>,
  right: Readonly<{ observedMeanLearnableBits: number; candidateIndex: bigint }>,
): number => {
  const scoreOrder = right.observedMeanLearnableBits - left.observedMeanLearnableBits;
  if (scoreOrder !== 0) return scoreOrder;
  return left.candidateIndex < right.candidateIndex ? -1 : left.candidateIndex > right.candidateIndex ? 1 : 0;
};

const parseArm = (value: unknown, path: string, expectedKind: TenChordArmKind, errors: string[]): TenChordArm | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a search arm object");
  expectExactKeys(value, ["kind", "results", "trace"], path, errors);
  if (value.kind !== expectedKind) addError(errors, `${path}.kind`, `expected ${expectedKind}`);
  if (Array.isArray(value.trace) && wireFNV64Attestation(value.trace) !== EXPECTED_TRACE_ATTESTATIONS[expectedKind]) {
    addError(errors, `${path}.trace`, "does not match the static complete-trace FNV64 attestation");
  }
  if (Array.isArray(value.results)) {
    value.results.forEach((result, index) => {
      if (wireFNV64Attestation(result) !== EXPECTED_RESULT_ATTESTATIONS[expectedKind][index]) {
        addError(errors, `${path}.results[${index}]`, "does not match the static complete-result FNV64 attestation");
      }
    });
  }
  const parsedResults = Array.isArray(value.results)
    ? value.results.map((result, index) => parseResult(result, `${path}.results[${index}]`, errors))
    : undefined;
  const parsedTrace = Array.isArray(value.trace)
    ? value.trace.map((trace, index) => parseTrace(trace, `${path}.trace[${index}]`, expectedKind, index, errors))
    : undefined;
  if (!parsedResults || parsedResults.some((result) => result === undefined) || parsedResults.length !== 16) {
    addError(errors, `${path}.results`, "expected exactly sixteen complete finalists");
    return undefined;
  }
  if (!parsedTrace || parsedTrace.some((trace) => trace === undefined) || parsedTrace.length !== 256) {
    addError(errors, `${path}.trace`, "expected exactly 256 equal-budget evaluations");
    return undefined;
  }
  const results = parsedResults as TenChordResult[];
  const trace = parsedTrace as TenChordTrace[];
  if (new Set(results.map((result) => result.candidateIndexText)).size !== results.length ||
      new Set(results.map((result) => result.canonicalPathId)).size !== results.length) {
    addError(errors, `${path}.results`, "finalist candidate indices and path IDs must be unique within an arm");
  }
  if (new Set(trace.map((item) => item.candidateIndexText)).size !== trace.length ||
      new Set(trace.map((item) => item.canonicalPathId)).size !== trace.length) {
    addError(errors, `${path}.trace`, "evaluated candidate indices and path IDs must be unique within an arm");
  }
  const rankedTrace = [...trace].sort(compareTenChordPrimaryRank).slice(0, 16);
  results.forEach((result, index) => {
    const ranked = rankedTrace[index];
    if (!ranked || ranked.candidateIndexText !== result.candidateIndexText ||
        ranked.canonicalPathId !== result.canonicalPathId ||
        !within(ranked.observedMeanLearnableBits, result.meanLearnableBits)) {
      addError(errors, `${path}.results[${index}]`, "does not match descending primary-score trace rank");
    }
  });
  return { kind: expectedKind, results, trace };
};

export const tenChordWireResultAttestation = wireFNV64Attestation;

export const parseUnconstrainedTenChordCorpus = (value: unknown): UnconstrainedTenChordParseResult => {
  const errors: string[] = [];
  if (!isRecord(value)) return { ok: false, errors: ["$: expected a corpus object"] };
  expectExactKeys(value, [
    "arms", "attestationContract", "boBeatRandomAtEqualBudget", "chartFingerprint", "domain",
    "experiment", "initialRankCorrelation", "observerFingerprint", "provenance", "relationFingerprint",
    "samplerFingerprint", "schemaVersion", "searchFingerprint",
  ], "$", errors);
  if (value.schemaVersion !== 1) addError(errors, "$.schemaVersion", "expected schema version 1");
  if (value.domain !== "unconstrained-ten-chord-diatonic-bo") addError(errors, "$.domain", "unexpected corpus domain");
  if (value.observerFingerprint !== TEN_CHORD_OBSERVER_FINGERPRINT) addError(errors, "$.observerFingerprint", "unexpected primary observer or seeds");
  if (value.relationFingerprint !== TEN_CHORD_RELATION_FINGERPRINT) addError(errors, "$.relationFingerprint", "unexpected 25→12 relation");
  if (value.samplerFingerprint !== TEN_CHORD_SAMPLER_FINGERPRINT) addError(errors, "$.samplerFingerprint", "unexpected raw-space sampler");
  if (value.chartFingerprint !== TEN_CHORD_CHART_FINGERPRINT) addError(errors, "$.chartFingerprint", "unexpected optimizer chart");
  if (value.searchFingerprint !== TEN_CHORD_SEARCH_FINGERPRINT) addError(errors, "$.searchFingerprint", "unexpected finite search contract");
  if (value.attestationContract !== "strict-browser-static-fnv64-binds-each-complete-result-payload") {
    addError(errors, "$.attestationContract", "unexpected or removed result-attestation contract");
  }

  let experiment: UnconstrainedTenChordCorpus["experiment"] | undefined;
  if (!isRecord(value.experiment)) addError(errors, "$.experiment", "expected experiment metadata");
  else {
    expectExactKeys(value.experiment, [
      "bpm", "candidateQuotient", "candidateSpaceCardinality", "chordCardinalityMaximum",
      "chordCardinalityMinimum", "claimScope", "diatonicRole", "durationBeatsPerChord",
      "featureDimension", "heldOutFinalistCountPerArm", "heldOutRole", "initialDesignSize",
      "inputDimension", "logicalBudgetPerArm", "noAdjacentDuplicateSupport", "outputDimension",
      "pathLength", "proposalPoolActualSize", "proposalPoolTargetSize", "ranking", "relationOrbit",
      "samplesPerCandidate", "selectedResultCountPerArm", "ucbKappa",
    ], "$.experiment", errors);
    const exact =
      value.experiment.bpm === 72 && value.experiment.candidateQuotient === "T12-canonical-path" &&
      value.experiment.candidateSpaceCardinality === CANDIDATE_SPACE_CARDINALITY.toString() &&
      value.experiment.chordCardinalityMinimum === 3 && value.experiment.chordCardinalityMaximum === 5 &&
      value.experiment.claimScope === "finite-proposal-cohort-and-budget-only" &&
      value.experiment.diatonicRole === "surrogate-coordinate-only" && value.experiment.durationBeatsPerChord === 1 &&
      value.experiment.featureDimension === 129 && value.experiment.heldOutFinalistCountPerArm === 16 &&
      value.experiment.heldOutRole === "diagnostic-only-no-reranking-seeds-100-through-107" &&
      value.experiment.initialDesignSize === 64 && value.experiment.inputDimension === 25 &&
      value.experiment.logicalBudgetPerArm === 256 && value.experiment.noAdjacentDuplicateSupport === true &&
      value.experiment.outputDimension === 12 && value.experiment.pathLength === 10 &&
      value.experiment.proposalPoolActualSize === 1024 && value.experiment.proposalPoolTargetSize === 1024 &&
      value.experiment.ranking === "descending-primary-eight-seed-mean-learnable-bits" &&
      value.experiment.relationOrbit === "T12" && value.experiment.samplesPerCandidate === 96 &&
      value.experiment.selectedResultCountPerArm === 16 && value.experiment.ucbKappa === 2;
    if (!exact) addError(errors, "$.experiment", "metadata does not match the pinned ten-chord experiment");
    if (value.experiment.bpm === 72 && value.experiment.durationBeatsPerChord === 1) experiment = { bpm: 72, durationBeatsPerChord: 1 };
  }

  let provenance: UnconstrainedTenChordCorpus["provenance"] | undefined;
  if (!isRecord(value.provenance)) addError(errors, "$.provenance", "expected provenance object");
  else {
    expectExactKeys(value.provenance, [
      "commercialUseClaim", "implementation", "license", "paper", "referenceCommit", "referenceUrl",
    ], "$.provenance", errors);
    const exact = value.provenance.commercialUseClaim === false &&
      value.provenance.implementation === "independent Haskell; reference Python is not imported or executed" &&
      value.provenance.license === "Apache-2.0 plus Tufts Open Source License Rider v1, Academic Use Only" &&
      value.provenance.paper === "arXiv:2607.18433v1" &&
      value.provenance.referenceCommit === "22541fa076c8dc11e182c5d611a1beec11662ad1" &&
      value.provenance.referenceUrl === "https://github.com/Zhangyanbo/learnable-novelty";
    if (!exact) addError(errors, "$.provenance", "unknown, removed, or commercially widened provenance");
    if (exact) provenance = value.provenance as UnconstrainedTenChordCorpus["provenance"];
  }

  const rankCorrelation = parseFiniteNumber(value.initialRankCorrelation, "$.initialRankCorrelation", errors);
  if (rankCorrelation !== undefined && (rankCorrelation < -1 || rankCorrelation > 1 || !within(rankCorrelation, 0.26176470588235295))) {
    addError(errors, "$.initialRankCorrelation", "unexpected finite initial rank correlation");
  }
  if (typeof value.boBeatRandomAtEqualBudget !== "boolean") addError(errors, "$.boBeatRandomAtEqualBudget", "expected a boolean outcome");

  const parsedArms = Array.isArray(value.arms)
    ? value.arms.map((arm, index) => parseArm(arm, `$.arms[${index}]`, ARM_KINDS[index] ?? ARM_KINDS[0], errors))
    : undefined;
  if (!parsedArms || parsedArms.some((arm) => arm === undefined) || parsedArms.length !== 2) {
    addError(errors, "$.arms", "expected BO then equal-budget-random arms");
  }
  const arms = parsedArms && !parsedArms.some((arm) => arm === undefined) && parsedArms.length === 2
    ? parsedArms as [TenChordArm, TenChordArm]
    : undefined;
  if (arms) {
    for (let index = 0; index < 64; index += 1) {
      const bo = arms[0].trace[index]!;
      const random = arms[1].trace[index]!;
      if (bo.candidateIndexText !== random.candidateIndexText || bo.canonicalPathId !== random.canonicalPathId ||
          bo.iteration !== random.iteration || !within(bo.observedMeanLearnableBits, random.observedMeanLearnableBits) ||
          bo.acquisition !== random.acquisition || bo.predictedMean !== random.predictedMean ||
          bo.predictedStandardDeviation !== random.predictedStandardDeviation) {
        addError(errors, `$.arms.initialDesign[${index}]`, "the two arms must share the same 64 initial evaluations");
      }
    }
    const candidateToPath = new Map<string, string>();
    const pathToCandidate = new Map<string, string>();
    for (const item of arms.flatMap((arm) => [...arm.trace, ...arm.results])) {
      const knownPath = candidateToPath.get(item.candidateIndexText);
      const knownCandidate = pathToCandidate.get(item.canonicalPathId);
      if ((knownPath && knownPath !== item.canonicalPathId) || (knownCandidate && knownCandidate !== item.candidateIndexText)) {
        addError(errors, "$.arms", "candidate indices and canonical path IDs must form a stable one-to-one mapping");
      }
      candidateToPath.set(item.candidateIndexText, item.canonicalPathId);
      pathToCandidate.set(item.canonicalPathId, item.candidateIndexText);
    }
    const derivedOutcome = arms[0].results[0]!.meanLearnableBits > arms[1].results[0]!.meanLearnableBits;
    if (value.boBeatRandomAtEqualBudget !== derivedOutcome || value.boBeatRandomAtEqualBudget !== false) {
      addError(errors, "$.boBeatRandomAtEqualBudget", "must honestly report that BO did not beat random");
    }
  }

  if (errors.length || !experiment || !provenance || rankCorrelation === undefined || !arms || typeof value.boBeatRandomAtEqualBudget !== "boolean") {
    return { ok: false, errors };
  }
  return {
    ok: true,
    value: {
      schemaVersion: 1,
      domain: "unconstrained-ten-chord-diatonic-bo",
      experiment,
      initialRankCorrelation: rankCorrelation,
      boBeatRandomAtEqualBudget: value.boBeatRandomAtEqualBudget,
      provenance,
      arms,
    },
  };
};
