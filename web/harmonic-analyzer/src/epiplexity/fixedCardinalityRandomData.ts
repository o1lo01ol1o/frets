import {
  addError,
  canonicalWireJson,
  fnv64BytesAttestation,
  isRecord,
  parseFiniteNumber,
  parseNonNegativeInteger,
  parseString,
  wireFNV64Attestation,
  type UnknownRecord,
} from "./boundaryParsing";

export const FIXED_CARDINALITY_CARDINALITIES = [2, 3, 4, 5, 6] as const;
export type FixedCardinalitySize = (typeof FIXED_CARDINALITY_CARDINALITIES)[number];
export const FIXED_CARDINALITY_SEEDS = [0, 1, 2, 3, 4, 5, 6, 7] as const;

export const FIXED_CARDINALITY_OBSERVER_FINGERPRINT =
  "learnable-novelty-v2;architecture=4x-affine-preactnorm-elu;prng=System.Random.StdGen@random-1.2.1.3;drawOrder=layer-major-row-major-weights-then-bias;initialization=uniform[-1,1]/sqrt(fan-in);frozenMapGoldenFNV64=30ba4e212477f37f;width=24;ridge=0.1;eta=1.0;featureEpsilon=1.0e-8;preActEpsilon=1.0e-5;seeds=[0,1,2,3,4,5,6,7]";
export const FIXED_CARDINALITY_RELATION_FINGERPRINT =
  "unconstrained-ten-chord-context2-next-chord-v1;input=previous12,current12,present1;output=next12;orbit=T12;pathLength=10;samples=96;sigmaY=1";
export const FIXED_CARDINALITY_SAMPLER_FINGERPRINT =
  "fixed-cardinality-random-v1;cardinalities=2,3,4,5,6;raw-space=choose(12,k)*[choose(12,k)-1]^9;draw=deterministic-pseudorandom-raw-path-pushforward;source=one-64bit-splitmix64-seed;words=offset-mixed-0-3;assembly=256bit-msb-first;reduction=mod-raw-space;bias=negligible-modulo;uniformity=not-claimed;quotient=T12-first-admitted;quotient-weights=orbit-size;dedupe=canonical-path;adjacent-supports-distinct";
export const FIXED_CARDINALITY_EXPERIMENT_FINGERPRINT =
  "fixed-cardinality-random-diatonicity-v1;cohortPerCardinality=512;selectedPerCardinality=16;ranking=descending-primary-mean-then-ascending-raw-index;primaryObserver=default-width24-ridge0.1-target1-eta1-seeds0-7;relation=context2-next-chord-T12-96x25to12;diagnostics=posthoc-global-diatonic-coverage-and-independent-tertian;coverageTie=max-covered-then-max-contained-then-min-tonic;tertianTie=max-exact-matches-then-min-tonic;summary=average-rank-spearman-ties;window=min(32,cohort);sampler=fixed-cardinality-random-v1;cardinalities=2,3,4,5,6;raw-space=choose(12,k)*[choose(12,k)-1]^9;draw=deterministic-pseudorandom-raw-path-pushforward;source=one-64bit-splitmix64-seed;words=offset-mixed-0-3;assembly=256bit-msb-first;reduction=mod-raw-space;bias=negligible-modulo;uniformity=not-claimed;quotient=T12-first-admitted;quotient-weights=orbit-size;dedupe=canonical-path;adjacent-supports-distinct";
export const FIXED_CARDINALITY_ATTESTATION_CONTRACT =
  "strict-browser-static-fnv64-pins-complete-ranked-cohort-and-summary-payloads-independently";

export const FIXED_CARDINALITY_COHORT_ATTESTATIONS: Readonly<Record<FixedCardinalitySize, string>> = {
  2: "b333c8989eb19e89",
  3: "6968363f60e058bb",
  4: "58ebf6806f081980",
  5: "31d4b0a2f4a118cb",
  6: "ceec358df97c2ff9",
};
export const FIXED_CARDINALITY_SUMMARY_ATTESTATIONS: Readonly<Record<FixedCardinalitySize, string>> = {
  2: "3cb47da8b2c037bd",
  3: "bda3f4db71feda11",
  4: "847a6e73eb2a8521",
  5: "3e468b57c76d531d",
  6: "62cfe34dd121a985",
};

const MAJOR_STEPS = [0, 2, 4, 5, 7, 9, 11] as const;
const COHORT_SIZE = 512;
const SELECTED_COUNT = 16;

const binom = (n: number, k: number): bigint => {
  if (k < 0 || k > n) return 0n;
  let result = 1n;
  for (let index = 0; index < k; index += 1) {
    result = (result * BigInt(n - index)) / BigInt(index + 1);
  }
  return result;
};

export const fixedCardinalityRawSpace = (cardinality: FixedCardinalitySize): bigint => {
  const universe = binom(12, cardinality);
  return universe * (universe - 1n) ** 9n;
};

export const FIXED_CARDINALITY_RAW_SPACES: Readonly<Record<FixedCardinalitySize, bigint>> = {
  2: fixedCardinalityRawSpace(2),
  3: fixedCardinalityRawSpace(3),
  4: fixedCardinalityRawSpace(4),
  5: fixedCardinalityRawSpace(5),
  6: fixedCardinalityRawSpace(6),
};

export type FixedCardinalityChord = Readonly<{
  cardinality: number;
  pitchClasses: readonly number[];
}>;
export type FixedCardinalityDiagnostics = Readonly<{
  coherenceTonicOffsetFromFirst: number;
  containedChordCount: number;
  containedChordRatio: number;
  coverageRatio: number;
  coveredNoteCount: number;
  tertianMatchRatio: number;
  tertianMatchedChordCount: number;
  tertianTonicOffsetFromFirst: number;
  totalNoteCount: number;
}>;
export type FixedCardinalityResult = Readonly<{
  candidateIndex: bigint;
  candidateIndexText: string;
  canonicalPathId: string;
  diagnostics: FixedCardinalityDiagnostics;
  ensembleMemberCount: number;
  ensembleSeeds: readonly number[];
  meanLearnableBits: number;
  meanResidualSquare: number;
  path: Readonly<{ chords: readonly FixedCardinalityChord[] }>;
  rank: number;
  stdLearnableBits: number;
}>;
export type FixedCardinalityMetricSummary = Readonly<{
  bottom32Mean: number;
  cohortMean: number;
  spearmanWithPrimary: number;
  top32Mean: number;
}>;
export type FixedCardinalityPrimarySummary = Readonly<{
  bottom32Mean: number;
  cohortMean: number;
  maximum: number;
  minimum: number;
  top32Mean: number;
}>;
export type FixedCardinalitySummary = Readonly<{
  containedChordRatio: FixedCardinalityMetricSummary;
  coverageRatio: FixedCardinalityMetricSummary;
  primaryScore: FixedCardinalityPrimarySummary;
  tertianMatchRatio: FixedCardinalityMetricSummary;
}>;
export type FixedCardinalityCohort = Readonly<{
  candidateSpaceCardinality: string;
  cardinality: FixedCardinalitySize;
  cohortSize: number;
  rankedResults: readonly FixedCardinalityResult[];
  selectedResults: readonly FixedCardinalityResult[];
  summary: FixedCardinalitySummary;
}>;
export type FixedCardinalityRandomCorpus = Readonly<{
  schemaVersion: 1;
  domain: "fixed-cardinality-random-ten-chord-diatonicity";
  attestationContract: typeof FIXED_CARDINALITY_ATTESTATION_CONTRACT;
  observerFingerprint: string;
  relationFingerprint: string;
  samplerFingerprint: string;
  experimentFingerprint: string;
  provenance: Readonly<{
    license: string;
    paper: string;
    referenceUrl: string;
    referenceCommit: string;
    implementation: string;
    commercialUseClaim: false;
  }>;
  experiment: Readonly<{
    bpm: 72;
    cardinalities: readonly FixedCardinalitySize[];
    cohortSizePerCardinality: 512;
    durationBeatsPerChord: 1;
    inputDimension: 25;
    noAdjacentDuplicateSupport: true;
    outputDimension: 12;
    pathLength: 10;
    relationOrbit: "T12";
    samplesPerCandidate: 96;
    searchKind: "deterministic-random-only-no-BO";
    selectedResultCountPerCardinality: 16;
    claimScope: string;
    diagnosticRole: string;
    coverageDiagnostic: string;
    tertianDiagnostic: string;
    ranking: string;
    samplingKind: string;
    candidateQuotient: string;
  }>;
  cohorts: readonly FixedCardinalityCohort[];
}>;
export type FixedCardinalityParseResult =
  | Readonly<{ ok: true; value: FixedCardinalityRandomCorpus }>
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
const comparePaths = (left: readonly FixedCardinalityChord[], right: readonly FixedCardinalityChord[]): number => {
  for (let index = 0; index < Math.min(left.length, right.length); index += 1) {
    const difference = compareNumberArrays(left[index]!.pitchClasses, right[index]!.pitchClasses);
    if (difference !== 0) return difference;
  }
  return left.length - right.length;
};
const transposeChord = (chord: FixedCardinalityChord, amount: number): FixedCardinalityChord => ({
  ...chord,
  pitchClasses: chord.pitchClasses.map((pitch) => (pitch + amount) % 12).sort((a, b) => a - b),
});

export const fixedCardinalityCanonicalChords = (
  chords: readonly FixedCardinalityChord[],
): readonly FixedCardinalityChord[] => {
  const transpositions = [...Array(12).keys()].map((amount) => chords.map((chord) => transposeChord(chord, amount)));
  let best = transpositions[0]!;
  for (const candidate of transpositions) {
    if (comparePaths(candidate, best) < 0) best = candidate;
  }
  return best;
};

// The Haskell exporter hashes canonical-path bytes with FNV-1a (xor before
// multiply), using the same primitive as payload attestations over different bytes.
const fnv1aPathHash = (bytes: readonly number[]): string => {
  let hash = 0xcbf29ce484222325n;
  for (const byte of bytes) {
    hash = BigInt.asUintN(64, (hash ^ BigInt(byte)) * 0x100000001b3n);
  }
  return hash.toString(16).padStart(16, "0");
};
export const fixedCardinalityPathId = (chords: readonly FixedCardinalityChord[]): string => {
  const bytes = chords.flatMap((chord) => [chord.pitchClasses.length, ...chord.pitchClasses]);
  return `fixed-ten-path-fnv64-${fnv1aPathHash(bytes)}`;
};

const majorStep = (degree: number): number =>
  MAJOR_STEPS[((degree % 7) + 7) % 7]!;

export const fixedCardinalityDiagnostics = (
  chords: readonly FixedCardinalityChord[],
): FixedCardinalityDiagnostics => {
  const cardinality = chords[0]!.pitchClasses.length;
  const firstGauge = Math.min(...chords[0]!.pitchClasses);
  const totalNoteCount = chords.length * cardinality;
  const coherenceCandidates = [...Array(12).keys()].map((tonic) => {
    const scale = new Set(MAJOR_STEPS.map((step) => (tonic + step) % 12));
    let covered = 0;
    let contained = 0;
    for (const chord of chords) {
      const support = new Set(chord.pitchClasses);
      let inside = 0;
      for (const pitch of chord.pitchClasses) if (scale.has(pitch)) inside += 1;
      covered += inside;
      if (support.size === chord.pitchClasses.length && [...support].every((pitch) => scale.has(pitch))) contained += 1;
    }
    return { tonic, covered, contained };
  });
  const coherenceBest = coherenceCandidates.reduce((best, candidate) => {
    if (candidate.covered > best.covered) return candidate;
    if (candidate.covered < best.covered) return best;
    if (candidate.contained > best.contained) return candidate;
    if (candidate.contained < best.contained) return best;
    return candidate.tonic < best.tonic ? candidate : best;
  });
  const tertianCandidates = [...Array(12).keys()].map((tonic) => {
    const recipes = new Set<string>();
    for (let degree = 0; degree < 7; degree += 1) {
      const recipe = [...Array(cardinality).keys()]
        .map((offset) => (tonic + majorStep((degree + 2 * offset) % 7)) % 12)
        .sort((a, b) => a - b);
      recipes.add(recipe.join(","));
    }
    let matches = 0;
    for (const chord of chords) {
      if (recipes.has([...chord.pitchClasses].sort((a, b) => a - b).join(","))) matches += 1;
    }
    return { tonic, matches };
  });
  const tertianBest = tertianCandidates.reduce((best, candidate) => {
    if (candidate.matches > best.matches) return candidate;
    if (candidate.matches < best.matches) return best;
    return candidate.tonic < best.tonic ? candidate : best;
  });
  const coverageRatio = coherenceBest.covered / totalNoteCount;
  const containedChordRatio = coherenceBest.contained / chords.length;
  const tertianMatchRatio = tertianBest.matches / chords.length;
  return {
    coherenceTonicOffsetFromFirst: (((coherenceBest.tonic - firstGauge) % 12) + 12) % 12,
    coveredNoteCount: coherenceBest.covered,
    totalNoteCount,
    coverageRatio,
    containedChordCount: coherenceBest.contained,
    containedChordRatio,
    tertianTonicOffsetFromFirst: (((tertianBest.tonic - firstGauge) % 12) + 12) % 12,
    tertianMatchedChordCount: tertianBest.matches,
    tertianMatchRatio,
  };
};

export const averageRankSpearman = (primary: readonly number[], metric: readonly number[]): number => {
  if (primary.length !== metric.length) return Number.NaN;
  const rank = (values: readonly number[]): number[] => {
    const order = [...values.keys()].sort((left, right) => {
      const difference = values[left]! - values[right]!;
      return difference !== 0 ? difference : left - right;
    });
    const ranks = new Array<number>(values.length).fill(0);
    let index = 0;
    while (index < order.length) {
      let end = index;
      while (end + 1 < order.length && values[order[end + 1]!] === values[order[index]!]) end += 1;
      const average = (index + end) / 2 + 1;
      for (let cursor = index; cursor <= end; cursor += 1) ranks[order[cursor]!] = average;
      index = end + 1;
    }
    return ranks;
  };
  const primaryRanks = rank(primary);
  const metricRanks = rank(metric);
  const primaryMean = stableMean(primaryRanks);
  const metricMean = stableMean(metricRanks);
  let covariance = 0;
  let primaryVariance = 0;
  let metricVariance = 0;
  for (let index = 0; index < primaryRanks.length; index += 1) {
    const primaryDelta = primaryRanks[index]! - primaryMean;
    const metricDelta = metricRanks[index]! - metricMean;
    covariance += primaryDelta * metricDelta;
    primaryVariance += primaryDelta * primaryDelta;
    metricVariance += metricDelta * metricDelta;
  }
  if (primaryVariance === 0 || metricVariance === 0) return 0;
  return covariance / Math.sqrt(primaryVariance * metricVariance);
};

const parseCandidateIndex = (value: unknown, path: string, errors: string[], space: bigint): string | undefined => {
  if (typeof value !== "string" || !/^(0|[1-9]\d*)$/.test(value)) {
    return addError(errors, path, "expected a canonical non-negative decimal bigint");
  }
  try {
    const parsed = BigInt(value);
    if (parsed >= space) {
      return addError(errors, path, "outside the exact cardinality-specific raw candidate space");
    }
    return value;
  } catch {
    return addError(errors, path, "invalid candidate bigint");
  }
};

const parseChord = (value: unknown, path: string, errors: string[], cardinality: number): FixedCardinalityChord | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a chord object");
  expectExactKeys(value, ["cardinality", "pitchClasses"], path, errors);
  const declared = parseNonNegativeInteger(value.cardinality, `${path}.cardinality`, errors);
  if (!Array.isArray(value.pitchClasses)) return addError(errors, `${path}.pitchClasses`, "expected a pitch-class array");
  const parsed = value.pitchClasses.map((pitch, index) =>
    parseBoundedInteger(pitch, 0, 11, `${path}.pitchClasses[${index}]`, errors));
  if (parsed.some((pitch) => pitch === undefined) || declared === undefined) return undefined;
  const pitchClasses = parsed as number[];
  if (declared !== cardinality || pitchClasses.length !== cardinality) {
    addError(errors, path, "cardinality must equal the fixed cohort cardinality and the pitch-class count");
  }
  const sortedUnique = [...new Set(pitchClasses)].sort((a, b) => a - b);
  if (!sameNumbers(pitchClasses, sortedUnique)) addError(errors, `${path}.pitchClasses`, "must be sorted and duplicate-free");
  return { cardinality: declared, pitchClasses };
};

const parseDiagnostics = (
  value: unknown,
  path: string,
  errors: string[],
  chords: readonly FixedCardinalityChord[],
  cardinality: number,
): FixedCardinalityDiagnostics | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a diagnostics object");
  expectExactKeys(value, [
    "coherenceTonicOffsetFromFirst", "containedChordCount", "containedChordRatio",
    "coverageRatio", "coveredNoteCount", "tertianMatchRatio", "tertianMatchedChordCount",
    "tertianTonicOffsetFromFirst", "totalNoteCount",
  ], path, errors);
  const coherenceTonicOffsetFromFirst = parseBoundedInteger(value.coherenceTonicOffsetFromFirst, 0, 11, `${path}.coherenceTonicOffsetFromFirst`, errors);
  const coveredNoteCount = parseNonNegativeInteger(value.coveredNoteCount, `${path}.coveredNoteCount`, errors);
  const totalNoteCount = parsePositiveCount(value.totalNoteCount, `${path}.totalNoteCount`, errors);
  const containedChordCount = parseNonNegativeInteger(value.containedChordCount, `${path}.containedChordCount`, errors);
  const tertianTonicOffsetFromFirst = parseBoundedInteger(value.tertianTonicOffsetFromFirst, 0, 11, `${path}.tertianTonicOffsetFromFirst`, errors);
  const tertianMatchedChordCount = parseNonNegativeInteger(value.tertianMatchedChordCount, `${path}.tertianMatchedChordCount`, errors);
  const coverageRatio = parseNonNegativeFinite(value.coverageRatio, `${path}.coverageRatio`, errors);
  const containedChordRatio = parseNonNegativeFinite(value.containedChordRatio, `${path}.containedChordRatio`, errors);
  const tertianMatchRatio = parseNonNegativeFinite(value.tertianMatchRatio, `${path}.tertianMatchRatio`, errors);
  if ([coherenceTonicOffsetFromFirst, coveredNoteCount, totalNoteCount, containedChordCount,
       tertianTonicOffsetFromFirst, tertianMatchedChordCount, coverageRatio, containedChordRatio,
       tertianMatchRatio].some((item) => item === undefined)) return undefined;
  const checkedCovered = coveredNoteCount!;
  const checkedTotal = totalNoteCount!;
  const checkedContained = containedChordCount!;
  const checkedTertianMatches = tertianMatchedChordCount!;
  if (checkedContained > 10 || checkedTertianMatches > 10) {
    addError(errors, path, "chord counts cannot exceed the ten-chord path");
  }
  if (checkedTotal !== chords.length * cardinality) {
    addError(errors, `${path}.totalNoteCount`, `expected ten times the fixed cardinality (${chords.length * cardinality})`);
  }
  if (checkedCovered < checkedContained * cardinality || checkedCovered > checkedTotal) {
    addError(errors, `${path}.coveredNoteCount`, "must sit between containment total and the full support total");
  }
  const recomputed = fixedCardinalityDiagnostics(chords);
  if (coherenceTonicOffsetFromFirst !== recomputed.coherenceTonicOffsetFromFirst ||
      checkedCovered !== recomputed.coveredNoteCount ||
      checkedTotal !== recomputed.totalNoteCount ||
      checkedContained !== recomputed.containedChordCount ||
      tertianTonicOffsetFromFirst !== recomputed.tertianTonicOffsetFromFirst ||
      checkedTertianMatches !== recomputed.tertianMatchedChordCount) {
    addError(errors, path, "integer diagnostics do not match the independently recomputed exact values");
  }
  if (coverageRatio !== recomputed.coverageRatio ||
      containedChordRatio !== recomputed.containedChordRatio ||
      tertianMatchRatio !== recomputed.tertianMatchRatio) {
    addError(errors, path, "diagnostic ratios do not equal exact integer divisions");
  }
  void checkedTertianMatches;
  return {
    coherenceTonicOffsetFromFirst: coherenceTonicOffsetFromFirst!,
    coveredNoteCount: coveredNoteCount!,
    totalNoteCount: totalNoteCount!,
    coverageRatio: coverageRatio!,
    containedChordCount: containedChordCount!,
    containedChordRatio: containedChordRatio!,
    tertianTonicOffsetFromFirst: tertianTonicOffsetFromFirst!,
    tertianMatchedChordCount: tertianMatchedChordCount!,
    tertianMatchRatio: tertianMatchRatio!,
  };
};

const parsePositiveCount = (value: unknown, path: string, errors: string[]): number | undefined => {
  const parsed = parseNonNegativeInteger(value, path, errors);
  if (parsed === undefined) return undefined;
  return parsed > 0 ? parsed : addError(errors, path, "expected a positive integer");
};

const parseResult = (
  value: unknown,
  path: string,
  errors: string[],
  expectedRank: number,
  cardinality: FixedCardinalitySize,
  space: bigint,
): FixedCardinalityResult | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a complete result object");
  expectExactKeys(value, [
    "candidateIndex", "canonicalPathId", "diagnostics", "ensembleMemberCount",
    "ensembleSeeds", "meanLearnableBits", "meanResidualSquare", "path", "rank", "stdLearnableBits",
  ], path, errors);
  const rank = parsePositiveCount(value.rank, `${path}.rank`, errors);
  const candidateIndexText = parseCandidateIndex(value.candidateIndex, `${path}.candidateIndex`, errors, space);
  const canonicalId = parseCanonicalPathId(value.canonicalPathId, `${path}.canonicalPathId`, errors);
  const meanLearnableBits = parseNonNegativeFinite(value.meanLearnableBits, `${path}.meanLearnableBits`, errors);
  const stdLearnableBits = parseNonNegativeFinite(value.stdLearnableBits, `${path}.stdLearnableBits`, errors);
  const meanResidualSquare = parseNonNegativeFinite(value.meanResidualSquare, `${path}.meanResidualSquare`, errors);
  const ensembleMemberCount = parsePositiveCount(value.ensembleMemberCount, `${path}.ensembleMemberCount`, errors);
  const seeds = Array.isArray(value.ensembleSeeds)
    ? value.ensembleSeeds.map((seed, index) => parseBoundedInteger(seed, 0, 7, `${path}.ensembleSeeds[${index}]`, errors))
    : undefined;

  let chords: FixedCardinalityChord[] | undefined;
  if (!isRecord(value.path)) addError(errors, `${path}.path`, "expected a path object");
  else {
    expectExactKeys(value.path, ["chords"], `${path}.path`, errors);
    if (Array.isArray(value.path.chords)) {
      const parsed = value.path.chords.map((chord, index) => parseChord(chord, `${path}.path.chords[${index}]`, errors, cardinality));
      if (!parsed.some((chord) => chord === undefined)) chords = parsed as FixedCardinalityChord[];
    }
    if (!chords || chords.length !== 10) addError(errors, `${path}.path.chords`, "expected exactly ten checked chord supports");
  }

  let diagnostics: FixedCardinalityDiagnostics | undefined;
  if (chords?.length === 10) diagnostics = parseDiagnostics(value.diagnostics, `${path}.diagnostics`, errors, chords, cardinality);

  if (rank !== expectedRank) addError(errors, `${path}.rank`, `expected rank ${expectedRank}`);
  if (ensembleMemberCount !== 8) addError(errors, `${path}.ensembleMemberCount`, "expected the eight-seed observer ensemble");
  const seedsMissing = !seeds || seeds.some((seed) => seed === undefined);
  if (seedsMissing || !sameNumbers(seeds as number[], [...FIXED_CARDINALITY_SEEDS])) {
    addError(errors, `${path}.ensembleSeeds`, "expected exactly the fixed seeds 0..7");
  }
  if (chords?.length === 10) {
    chords.forEach((chord, index) => {
      if (index > 0 && sameNumbers(chord.pitchClasses, chords![index - 1]!.pitchClasses)) {
        addError(errors, `${path}.path.chords[${index}]`, "adjacent supports must differ");
      }
    });
    const canonical = fixedCardinalityCanonicalChords(chords);
    if (comparePaths(chords, canonical) !== 0) {
      addError(errors, `${path}.path.chords`, "path is not the T12-canonical representative");
    }
    if (canonicalId && canonicalId !== fixedCardinalityPathId(chords)) {
      addError(errors, `${path}.canonicalPathId`, "does not equal the raw-byte FNV-1a path identifier");
    }
  }

  if (!candidateIndexText || !canonicalId || !diagnostics || meanLearnableBits === undefined ||
      stdLearnableBits === undefined || meanResidualSquare === undefined || seedsMissing ||
      ensembleMemberCount === undefined || rank === undefined || !chords || chords.length !== 10) return undefined;
  return {
    candidateIndex: BigInt(candidateIndexText),
    candidateIndexText,
    canonicalPathId: canonicalId,
    diagnostics,
    ensembleMemberCount,
    ensembleSeeds: seeds as number[],
    meanLearnableBits,
    meanResidualSquare,
    path: { chords },
    rank: rank!,
    stdLearnableBits,
  };
};

const parseCanonicalPathId = (value: unknown, path: string, errors: string[]): string | undefined => {
  const parsed = parseString(value, path, errors);
  if (parsed === undefined) return undefined;
  return /^fixed-ten-path-fnv64-[0-9a-f]{16}$/.test(parsed)
    ? parsed
    : addError(errors, path, "expected a canonical fixed-ten-path FNV-1a-64 identifier");
};

const parseMetricSummary = (value: unknown, path: string, errors: string[]): FixedCardinalityMetricSummary | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a metric summary object");
  expectExactKeys(value, ["bottom32Mean", "cohortMean", "spearmanWithPrimary", "top32Mean"], path, errors);
  const bottom32Mean = parseNonNegativeFinite(value.bottom32Mean, `${path}.bottom32Mean`, errors);
  const cohortMean = parseNonNegativeFinite(value.cohortMean, `${path}.cohortMean`, errors);
  const top32Mean = parseNonNegativeFinite(value.top32Mean, `${path}.top32Mean`, errors);
  const spearman = parseFiniteNumber(value.spearmanWithPrimary, `${path}.spearmanWithPrimary`, errors);
  if (bottom32Mean === undefined || cohortMean === undefined || top32Mean === undefined || spearman === undefined) return undefined;
  if (spearman < -1 || spearman > 1) addError(errors, `${path}.spearmanWithPrimary`, "must lie in [-1,1]");
  return { bottom32Mean, cohortMean, spearmanWithPrimary: spearman, top32Mean };
};

const parsePrimarySummary = (value: unknown, path: string, errors: string[]): FixedCardinalityPrimarySummary | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a primary score summary object");
  expectExactKeys(value, ["bottom32Mean", "cohortMean", "maximum", "minimum", "top32Mean"], path, errors);
  const bottom32Mean = parseNonNegativeFinite(value.bottom32Mean, `${path}.bottom32Mean`, errors);
  const cohortMean = parseNonNegativeFinite(value.cohortMean, `${path}.cohortMean`, errors);
  const maximum = parseNonNegativeFinite(value.maximum, `${path}.maximum`, errors);
  const minimum = parseNonNegativeFinite(value.minimum, `${path}.minimum`, errors);
  const top32Mean = parseNonNegativeFinite(value.top32Mean, `${path}.top32Mean`, errors);
  if ([bottom32Mean, cohortMean, maximum, minimum, top32Mean].some((item) => item === undefined)) return undefined;
  return { bottom32Mean: bottom32Mean!, cohortMean: cohortMean!, maximum: maximum!, minimum: minimum!, top32Mean: top32Mean! };
};

const deriveMetricSummary = (
  primaryScores: readonly number[],
  metric: readonly number[],
): FixedCardinalityMetricSummary => ({
  cohortMean: stableMean(metric),
  top32Mean: stableMean(metric.slice(0, 32)),
  bottom32Mean: stableMean(metric.slice(-32)),
  spearmanWithPrimary: averageRankSpearman(primaryScores, metric),
});

const verifySummary = (
  summary: FixedCardinalitySummary,
  cohort: FixedCardinalityCohort,
  path: string,
  errors: string[],
): void => {
  const scores = cohort.rankedResults.map((result) => result.meanLearnableBits);
  const coverage = cohort.rankedResults.map((result) => result.diagnostics.coverageRatio);
  const contained = cohort.rankedResults.map((result) => result.diagnostics.containedChordRatio);
  const tertian = cohort.rankedResults.map((result) => result.diagnostics.tertianMatchRatio);
  const primary = summary.primaryScore;
  const derivedPrimary = {
    cohortMean: stableMean(scores),
    top32Mean: stableMean(scores.slice(0, 32)),
    bottom32Mean: stableMean(scores.slice(-32)),
    maximum: Math.max(...scores),
    minimum: Math.min(...scores),
  };
  if (!within(primary.cohortMean, derivedPrimary.cohortMean) || !within(primary.top32Mean, derivedPrimary.top32Mean) ||
      !within(primary.bottom32Mean, derivedPrimary.bottom32Mean) || !within(primary.maximum, derivedPrimary.maximum) ||
      !within(primary.minimum, derivedPrimary.minimum)) {
    addError(errors, `${path}.primaryScore`, "does not match the derived cohort score summary");
  }
  const deriveAndCheck = (label: string, candidate: FixedCardinalityMetricSummary, values: readonly number[]): void => {
    const derived = deriveMetricSummary(scores, values);
    if (!within(candidate.cohortMean, derived.cohortMean) || !within(candidate.top32Mean, derived.top32Mean) ||
        !within(candidate.bottom32Mean, derived.bottom32Mean) ||
        !within(candidate.spearmanWithPrimary, derived.spearmanWithPrimary)) {
      addError(errors, `${path}.${label}`, "does not match the derived tied-average-rank summary");
    }
  };
  deriveAndCheck("coverageRatio", summary.coverageRatio, coverage);
  deriveAndCheck("containedChordRatio", summary.containedChordRatio, contained);
  deriveAndCheck("tertianMatchRatio", summary.tertianMatchRatio, tertian);
};

const parseCohort = (value: unknown, path: string, errors: string[], cardinality: FixedCardinalitySize): FixedCardinalityCohort | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a cohort object");
  expectExactKeys(value, [
    "candidateSpaceCardinality", "cardinality", "cohortSize", "rankedResults", "selectedResults", "summary",
  ], path, errors);
  if (value.cardinality !== cardinality) addError(errors, `${path}.cardinality`, `expected cardinality ${cardinality}`);
  if (value.cohortSize !== COHORT_SIZE) addError(errors, `${path}.cohortSize`, `expected ${COHORT_SIZE} ranked candidates`);
  const space = FIXED_CARDINALITY_RAW_SPACES[cardinality];
  if (value.candidateSpaceCardinality !== space.toString()) {
    addError(errors, `${path}.candidateSpaceCardinality`, "does not equal C(12,k)*(C(12,k)-1)^9");
  }
  const ranked = Array.isArray(value.rankedResults)
    ? value.rankedResults.map((result, index) => parseResult(result, `${path}.rankedResults[${index}]`, errors, index + 1, cardinality, space))
    : undefined;
  const selected = Array.isArray(value.selectedResults)
    ? value.selectedResults.map((result, index) => parseResult(result, `${path}.selectedResults[${index}]`, errors, index + 1, cardinality, space))
    : undefined;
  if (!ranked || ranked.some((result) => result === undefined) || ranked.length !== COHORT_SIZE) {
    addError(errors, `${path}.rankedResults`, `expected exactly ${COHORT_SIZE} ranked results`);
  }
  if (!selected || selected.some((result) => result === undefined) || selected.length !== SELECTED_COUNT) {
    addError(errors, `${path}.selectedResults`, `expected exactly ${SELECTED_COUNT} selected results`);
  }
  const checkedRanked = ranked && !ranked.some((result) => result === undefined) && ranked.length === COHORT_SIZE
    ? ranked as FixedCardinalityResult[]
    : undefined;
  const checkedSelected = selected && !selected.some((result) => result === undefined) && selected.length === SELECTED_COUNT
    ? selected as FixedCardinalityResult[]
    : undefined;
  if (!checkedRanked || !checkedSelected) return undefined;

  const indexIds = new Set<string>();
  const pathIds = new Set<string>();
  for (const result of checkedRanked) {
    if (indexIds.has(result.candidateIndexText) || pathIds.has(result.canonicalPathId)) {
      addError(errors, `${path}.rankedResults`, "candidate indices and path IDs must be unique across the cohort");
    }
    indexIds.add(result.candidateIndexText);
    pathIds.add(result.canonicalPathId);
  }
  for (let index = 0; index + 1 < checkedRanked.length; index += 1) {
    const current = checkedRanked[index]!;
    const next = checkedRanked[index + 1]!;
    if (current.meanLearnableBits < next.meanLearnableBits) {
      addError(errors, `${path}.rankedResults`, "rank order must descend by primary mean learned bits");
    } else if (current.meanLearnableBits === next.meanLearnableBits &&
        current.candidateIndex > next.candidateIndex) {
      addError(errors, `${path}.rankedResults`, "tied primary scores must ascend by raw candidate index");
    }
  }
  for (let index = 0; index < checkedSelected.length; index += 1) {
    const selectedPayload = canonicalWireJson(fixedCardinalityResultWirePayload(checkedSelected[index]!));
    const rankedPayload = canonicalWireJson(fixedCardinalityResultWirePayload(checkedRanked[index]!));
    if (selectedPayload !== rankedPayload) {
      addError(errors, `${path}.selectedResults[${index}]`, "must exactly equal the complete corresponding top-sixteen ranked result payload");
    }
  }

  let summary: FixedCardinalitySummary | undefined;
  if (!isRecord(value.summary)) addError(errors, `${path}.summary`, "expected a cohort summary object");
  else {
    expectExactKeys(value.summary, ["containedChordRatio", "coverageRatio", "primaryScore", "tertianMatchRatio"], `${path}.summary`, errors);
    const primaryScore = parsePrimarySummary(value.summary.primaryScore, `${path}.summary.primaryScore`, errors);
    const coverageRatio = parseMetricSummary(value.summary.coverageRatio, `${path}.summary.coverageRatio`, errors);
    const containedChordRatio = parseMetricSummary(value.summary.containedChordRatio, `${path}.summary.containedChordRatio`, errors);
    const tertianMatchRatio = parseMetricSummary(value.summary.tertianMatchRatio, `${path}.summary.tertianMatchRatio`, errors);
    if (primaryScore && coverageRatio && containedChordRatio && tertianMatchRatio) {
      summary = { primaryScore, coverageRatio, containedChordRatio, tertianMatchRatio };
    }
  }
  if (!summary) return undefined;

  const checkedCohort: FixedCardinalityCohort = {
    candidateSpaceCardinality: space.toString(),
    cardinality,
    cohortSize: COHORT_SIZE,
    rankedResults: checkedRanked,
    selectedResults: checkedSelected,
    summary,
  };
  verifySummary(summary, checkedCohort, path, errors);
  if (wireFNV64Attestation(fixedCardinalityCohortWirePayload(checkedCohort)) !== FIXED_CARDINALITY_COHORT_ATTESTATIONS[cardinality]) {
    addError(errors, `${path}`, "does not match the static complete-ranked-cohort FNV-1a attestation");
  }
  if (wireFNV64Attestation(summary) !== FIXED_CARDINALITY_SUMMARY_ATTESTATIONS[cardinality]) {
    addError(errors, `${path}.summary`, "does not match the static complete-summary FNV-1a attestation");
  }
  return checkedCohort;
};

// The wire hash payload mirrors the verified corpus objects without the
// in-memory bigint candidate field, which canonicalWireJson cannot encode.
const fixedCardinalityCohortWirePayload = (cohort: FixedCardinalityCohort): unknown => ({
  candidateSpaceCardinality: cohort.candidateSpaceCardinality,
  cardinality: cohort.cardinality,
  cohortSize: cohort.cohortSize,
  rankedResults: cohort.rankedResults.map(fixedCardinalityResultWirePayload),
  selectedResults: cohort.selectedResults.map(fixedCardinalityResultWirePayload),
  summary: cohort.summary,
});

const fixedCardinalityResultWirePayload = (result: FixedCardinalityResult): unknown => ({
  rank: result.rank,
  candidateIndex: result.candidateIndexText,
  canonicalPathId: result.canonicalPathId,
  meanLearnableBits: result.meanLearnableBits,
  stdLearnableBits: result.stdLearnableBits,
  meanResidualSquare: result.meanResidualSquare,
  ensembleMemberCount: result.ensembleMemberCount,
  ensembleSeeds: result.ensembleSeeds,
  diagnostics: result.diagnostics,
  path: result.path,
});

export const parseFixedCardinalityRandomCorpus = (value: unknown): FixedCardinalityParseResult => {
  const errors: string[] = [];
  if (!isRecord(value)) return { ok: false, errors: ["$: expected a corpus object"] };
  expectExactKeys(value, [
    "attestationContract", "cohorts", "domain", "experiment", "experimentFingerprint",
    "observerFingerprint", "provenance", "relationFingerprint", "samplerFingerprint", "schemaVersion",
  ], "$", errors);
  if (value.schemaVersion !== 1) addError(errors, "$.schemaVersion", "expected schema version 1");
  if (value.domain !== "fixed-cardinality-random-ten-chord-diatonicity") addError(errors, "$.domain", "unexpected corpus domain");
  if (value.observerFingerprint !== FIXED_CARDINALITY_OBSERVER_FINGERPRINT) addError(errors, "$.observerFingerprint", "unexpected primary observer or seeds");
  if (value.relationFingerprint !== FIXED_CARDINALITY_RELATION_FINGERPRINT) addError(errors, "$.relationFingerprint", "unexpected 25→12 relation");
  if (value.samplerFingerprint !== FIXED_CARDINALITY_SAMPLER_FINGERPRINT) addError(errors, "$.samplerFingerprint", "unexpected raw-space sampler");
  if (value.experimentFingerprint !== FIXED_CARDINALITY_EXPERIMENT_FINGERPRINT) addError(errors, "$.experimentFingerprint", "unexpected finite experiment contract");
  if (value.attestationContract !== FIXED_CARDINALITY_ATTESTATION_CONTRACT) {
    addError(errors, "$.attestationContract", "unexpected or removed payload-attestation contract");
  }

  if (!isRecord(value.experiment)) addError(errors, "$.experiment", "expected experiment metadata");
  else {
    expectExactKeys(value.experiment, [
      "bpm", "candidateQuotient", "cardinalities", "claimScope", "cohortSizePerCardinality",
      "coverageDiagnostic", "diagnosticRole", "durationBeatsPerChord", "inputDimension",
      "noAdjacentDuplicateSupport", "outputDimension", "pathLength", "ranking", "relationOrbit",
      "samplesPerCandidate", "samplingKind", "searchKind", "selectedResultCountPerCardinality",
      "tertianDiagnostic",
    ], "$.experiment", errors);
    const exact =
      value.experiment.bpm === 72 &&
      value.experiment.candidateQuotient === "T12-canonical-path" &&
      Array.isArray(value.experiment.cardinalities) &&
      value.experiment.cardinalities.length === FIXED_CARDINALITY_CARDINALITIES.length &&
      value.experiment.cardinalities.every((item, index) => item === FIXED_CARDINALITY_CARDINALITIES[index]) &&
      value.experiment.claimScope === "finite-random-cohorts-only-no-musical-quality-or-global-optimum-claim" &&
      value.experiment.cohortSizePerCardinality === COHORT_SIZE &&
      value.experiment.coverageDiagnostic === "best-global-transposed-major-collection-by-covered-notes-then-contained-chords" &&
      value.experiment.diagnosticRole === "post-hoc-only-never-used-for-generation-admission-scoring-or-ranking" &&
      value.experiment.durationBeatsPerChord === 1 &&
      value.experiment.inputDimension === 25 &&
      value.experiment.noAdjacentDuplicateSupport === true &&
      value.experiment.outputDimension === 12 &&
      value.experiment.pathLength === 10 &&
      value.experiment.ranking === "descending-primary-eight-seed-mean-learnable-bits-then-ascending-raw-index" &&
      value.experiment.relationOrbit === "T12" &&
      value.experiment.samplesPerCandidate === 96 &&
      value.experiment.samplingKind === "deterministic-pseudorandom-raw-path-pushforward;negligible-modulo-bias;uniformity-not-claimed;T12-quotient-orbit-size-weighted" &&
      value.experiment.searchKind === "deterministic-random-only-no-BO" &&
      value.experiment.selectedResultCountPerCardinality === SELECTED_COUNT &&
      value.experiment.tertianDiagnostic === "independently-best-global-transposed-major-collection-by-exact-k-note-stacked-third-matches";
    if (!exact) addError(errors, "$.experiment", "metadata does not match the pinned fixed-cardinality random experiment");
  }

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
  }

  const parsedCohorts = Array.isArray(value.cohorts)
    ? value.cohorts.map((cohort, index) => parseCohort(cohort, `$.cohorts[${index}]`, errors, FIXED_CARDINALITY_CARDINALITIES[index] ?? 2))
    : undefined;
  if (!parsedCohorts || parsedCohorts.some((cohort) => cohort === undefined) || parsedCohorts.length !== FIXED_CARDINALITY_CARDINALITIES.length) {
    addError(errors, "$.cohorts", "expected exactly five ascending cardinality cohorts 2..6");
  }
  const cohorts = parsedCohorts && !parsedCohorts.some((cohort) => cohort === undefined) &&
    parsedCohorts.length === FIXED_CARDINALITY_CARDINALITIES.length
    ? parsedCohorts as FixedCardinalityCohort[]
    : undefined;

  if (errors.length || !cohorts) return { ok: false, errors };
  return {
    ok: true,
    value: {
      schemaVersion: 1,
      domain: "fixed-cardinality-random-ten-chord-diatonicity",
      attestationContract: FIXED_CARDINALITY_ATTESTATION_CONTRACT,
      observerFingerprint: value.observerFingerprint as string,
      relationFingerprint: value.relationFingerprint as string,
      samplerFingerprint: value.samplerFingerprint as string,
      experimentFingerprint: value.experimentFingerprint as string,
      provenance: value.provenance as FixedCardinalityRandomCorpus["provenance"],
      experiment: value.experiment as FixedCardinalityRandomCorpus["experiment"],
      cohorts,
    },
  };
};
