import {
  MAX_BROWSER_MIDI_VOICES,
  addError,
  isRecord,
  parseFiniteNumber,
  parseNonNegativeInteger,
  parsePositiveInteger,
  parseRational,
  parseString,
  type ExactRational,
} from "./epiplexity/boundaryParsing";

export type { ExactRational } from "./epiplexity/boundaryParsing";

export type RhythmEvent = Readonly<{
  onset: ExactRational;
  duration: ExactRational;
}>;

export type RhythmAffine = Readonly<{
  linear: readonly [ExactRational, ExactRational, ExactRational, ExactRational];
  translation: readonly [ExactRational, ExactRational];
}>;

export type RhythmBlendResult = Readonly<{
  id: string;
  ordinal: number;
  rank: number;
  percentile: number;
  frames: readonly (readonly RhythmEvent[])[];
  affineImageFrame: number;
  affineImage: readonly RhythmEvent[];
  transitionFrameIndices: readonly [number, number];
  transitionFrames: readonly [readonly RhythmEvent[], readonly RhythmEvent[]];
  fitCost: ExactRational;
  reservoirScore: number;
  affine: RhythmAffine;
}>;

export type RhythmBlendResults = readonly [
  RhythmBlendResult,
  RhythmBlendResult,
  RhythmBlendResult,
  RhythmBlendResult,
  RhythmBlendResult,
  RhythmBlendResult,
  RhythmBlendResult,
  RhythmBlendResult,
];

export type RhythmBlendExample = Readonly<{
  id: string;
  title: string;
  sourceName: string;
  targetName: string;
  tradition: string;
  description: string;
  phraseBeats: ExactRational;
  bpm: number;
  source: readonly RhythmEvent[];
  target: readonly RhythmEvent[];
  candidatePoolSize: number;
  frontierSize: number;
  results: RhythmBlendResults;
}>;

export type RhythmBlendParseResult =
  | Readonly<{ status: "ready"; examples: readonly RhythmBlendExample[] }>
  | Readonly<{ status: "error"; errors: readonly string[] }>;

const parseEvent = (
  value: unknown,
  path: string,
  errors: string[],
): RhythmEvent | undefined => {
  if (!isRecord(value)) {
    return addError(errors, path, "expected an onset-duration event");
  }
  const onset = parseRational(value.onset, `${path}.onset`, errors);
  const duration = parseRational(value.duration, `${path}.duration`, errors);
  if (onset === undefined || duration === undefined) return undefined;
  if (duration.value <= 0) {
    return addError(errors, `${path}.duration`, "must be positive");
  }
  return { onset, duration };
};

const parseEventList = (
  value: unknown,
  path: string,
  errors: string[],
): readonly RhythmEvent[] | undefined => {
  if (!Array.isArray(value)) {
    return addError(errors, path, "expected an event array");
  }
  if (value.length > MAX_BROWSER_MIDI_VOICES) {
    return addError(
      errors,
      path,
      `expected at most ${MAX_BROWSER_MIDI_VOICES} events for independent sustained MIDI voices`,
    );
  }
  const parsed = value.map((event, index) => parseEvent(event, `${path}[${index}]`, errors));
  return parsed.some((event) => event === undefined)
    ? undefined
    : (parsed as RhythmEvent[]);
};

const parseFrames = (
  value: unknown,
  path: string,
  errors: string[],
): readonly (readonly RhythmEvent[])[] | undefined => {
  if (!Array.isArray(value) || value.length < 4) {
    return addError(errors, path, "expected source, two interior transitions, and target frames");
  }
  const parsed = value.map((frame, index) => parseEventList(frame, `${path}[${index}]`, errors));
  return parsed.some((frame) => frame === undefined)
    ? undefined
    : (parsed as RhythmEvent[][]);
};

const sameEventList = (
  left: readonly RhythmEvent[],
  right: readonly RhythmEvent[],
): boolean =>
  left.length === right.length &&
  left.every(
    (event, index) =>
      event.onset.numerator === right[index]?.onset.numerator &&
      event.onset.denominator === right[index]?.onset.denominator &&
      event.duration.numerator === right[index]?.duration.numerator &&
      event.duration.denominator === right[index]?.duration.denominator,
  );

const parseRationalTuple = <Length extends number>(
  value: unknown,
  length: Length,
  path: string,
  errors: string[],
): readonly ExactRational[] | undefined => {
  if (!Array.isArray(value) || value.length !== length) {
    return addError(errors, path, `expected exactly ${length} rational values`);
  }
  const parsed = value.map((entry, index) => parseRational(entry, `${path}[${index}]`, errors));
  return parsed.some((entry) => entry === undefined)
    ? undefined
    : (parsed as ExactRational[]);
};

const parseAffine = (
  value: unknown,
  path: string,
  errors: string[],
): RhythmAffine | undefined => {
  if (!isRecord(value)) {
    return addError(errors, path, "expected affine parameters");
  }
  const linear = parseRationalTuple(value.linear, 4, `${path}.linear`, errors);
  const translation = parseRationalTuple(value.translation, 2, `${path}.translation`, errors);
  return linear && translation
    ? {
        linear: linear as RhythmAffine["linear"],
        translation: translation as RhythmAffine["translation"],
      }
    : undefined;
};

const parseResult = (
  value: unknown,
  path: string,
  source: readonly RhythmEvent[],
  target: readonly RhythmEvent[],
  errors: string[],
): RhythmBlendResult | undefined => {
  if (!isRecord(value)) return addError(errors, path, "expected a result object");

  const id = parseString(value.id, `${path}.id`, errors);
  const ordinal = parsePositiveInteger(value.ordinal, `${path}.ordinal`, errors);
  const rank = parsePositiveInteger(value.rank, `${path}.rank`, errors);
  const percentile = parseFiniteNumber(value.percentile, `${path}.percentile`, errors);
  const frames = parseFrames(value.frames, `${path}.frames`, errors);
  const affineImageFrame = parseNonNegativeInteger(
    value.affineImageFrame,
    `${path}.affineImageFrame`,
    errors,
  );
  const fitCost = parseRational(value.fitCost, `${path}.fitCost`, errors);
  const reservoirScore = parseFiniteNumber(value.reservoirScore, `${path}.reservoirScore`, errors);
  const affine = parseAffine(value.affine, `${path}.affine`, errors);

  if (
    id === undefined ||
    ordinal === undefined ||
    rank === undefined ||
    percentile === undefined ||
    frames === undefined ||
    affineImageFrame === undefined ||
    fitCost === undefined ||
    reservoirScore === undefined ||
    affine === undefined
  ) {
    return undefined;
  }
  if (percentile < 0 || percentile > 1) {
    addError(errors, `${path}.percentile`, "must lie between zero and one");
    return undefined;
  }
  if (affineImageFrame >= frames.length) {
    addError(errors, `${path}.affineImageFrame`, "must identify an existing frame");
    return undefined;
  }
  if (!sameEventList(frames[0] ?? [], source)) {
    addError(errors, `${path}.frames[0]`, "must equal the declared source rhythm");
    return undefined;
  }
  if (!sameEventList(frames[frames.length - 1] ?? [], target)) {
    addError(errors, `${path}.frames[last]`, "must equal the declared target rhythm");
    return undefined;
  }
  const affineImage = frames[affineImageFrame];
  if (affineImage === undefined) {
    addError(errors, `${path}.affineImageFrame`, "must resolve to an interpolation frame");
    return undefined;
  }
  const pathEndIndex = frames.length - 1;
  const firstTransitionIndex = Math.max(1, Math.round(pathEndIndex / 3));
  const secondTransitionIndex = Math.min(pathEndIndex - 1, Math.round((2 * pathEndIndex) / 3));
  const firstTransition = frames[firstTransitionIndex];
  const secondTransition = frames[secondTransitionIndex];
  if (
    firstTransition === undefined ||
    secondTransition === undefined ||
    firstTransitionIndex >= secondTransitionIndex
  ) {
    addError(errors, `${path}.frames`, "must provide two ordered interior transition frames");
    return undefined;
  }
  if (sameEventList(firstTransition, secondTransition)) {
    addError(errors, `${path}.frames`, "interior transition bars must differ");
    return undefined;
  }

  return {
    id,
    ordinal,
    rank,
    percentile,
    frames,
    affineImageFrame,
    affineImage,
    transitionFrameIndices: [firstTransitionIndex, secondTransitionIndex],
    transitionFrames: [firstTransition, secondTransition],
    fitCost,
    reservoirScore,
    affine,
  };
};

const strictlyIncreasing = (values: readonly number[]): boolean =>
  values.every((value, index) => index === 0 || value > (values[index - 1] ?? value));

const nondecreasing = (values: readonly number[]): boolean =>
  values.every((value, index) => index === 0 || value >= (values[index - 1] ?? value));

const parseExample = (
  value: unknown,
  index: number,
  errors: string[],
): RhythmBlendExample | undefined => {
  const path = `examples[${index}]`;
  if (!isRecord(value)) return addError(errors, path, "expected an example object");

  const id = parseString(value.id, `${path}.id`, errors);
  const title = parseString(value.title, `${path}.title`, errors);
  const sourceName = parseString(value.sourceName, `${path}.sourceName`, errors);
  const targetName = parseString(value.targetName, `${path}.targetName`, errors);
  const tradition = parseString(value.tradition, `${path}.tradition`, errors);
  const description = parseString(value.description, `${path}.description`, errors);
  const phraseBeats = parseRational(value.phraseBeats, `${path}.phraseBeats`, errors);
  const bpm = parsePositiveInteger(value.bpm, `${path}.bpm`, errors);
  const source = parseEventList(value.source, `${path}.source`, errors);
  const target = parseEventList(value.target, `${path}.target`, errors);
  const candidatePoolSize = parsePositiveInteger(
    value.candidatePoolSize,
    `${path}.candidatePoolSize`,
    errors,
  );
  const frontierSize = parsePositiveInteger(value.frontierSize, `${path}.frontierSize`, errors);

  let results: readonly RhythmBlendResult[] | undefined;
  if (!Array.isArray(value.results) || source === undefined || target === undefined) {
    results = addError(errors, `${path}.results`, "expected a result array after valid endpoints");
  } else {
    const parsed = value.results.map((result, resultIndex) =>
      parseResult(result, `${path}.results[${resultIndex}]`, source, target, errors),
    );
    results = parsed.some((result) => result === undefined)
      ? undefined
      : (parsed as RhythmBlendResult[]);
  }

  if (
    id === undefined ||
    title === undefined ||
    sourceName === undefined ||
    targetName === undefined ||
    tradition === undefined ||
    description === undefined ||
    phraseBeats === undefined ||
    bpm === undefined ||
    source === undefined ||
    target === undefined ||
    candidatePoolSize === undefined ||
    frontierSize === undefined ||
    results === undefined
  ) {
    return undefined;
  }

  if (phraseBeats.value <= 0) {
    addError(errors, `${path}.phraseBeats`, "must be positive");
    return undefined;
  }
  if (results.length !== 8) {
    addError(errors, `${path}.results`, `expected exactly 8 strata, found ${results.length}`);
    return undefined;
  }
  if (candidatePoolSize < results.length) {
    addError(errors, `${path}.candidatePoolSize`, "must cover every selected result");
    return undefined;
  }
  if (frontierSize > candidatePoolSize) {
    addError(errors, `${path}.frontierSize`, "cannot exceed the candidate pool");
    return undefined;
  }
  if (!results.every((result, resultIndex) => result.ordinal === resultIndex + 1)) {
    addError(errors, `${path}.results`, "ordinals must be contiguous from one");
    return undefined;
  }
  if (!strictlyIncreasing(results.map((result) => result.rank))) {
    addError(errors, `${path}.results`, "candidate ranks must be strictly increasing");
    return undefined;
  }
  if (!strictlyIncreasing(results.map((result) => result.percentile))) {
    addError(errors, `${path}.results`, "epiplexity percentiles must be strictly increasing");
    return undefined;
  }
  if (!nondecreasing(results.map((result) => result.reservoirScore))) {
    addError(errors, `${path}.results`, "epiplexity scores must be nondecreasing");
    return undefined;
  }

  const eventsFitPhrase = (events: readonly RhythmEvent[]): boolean =>
    events.every(
      (event) =>
        event.onset.value >= 0 &&
        event.onset.value < phraseBeats.value &&
        event.onset.value + event.duration.value <= phraseBeats.value,
    );
  if (
    !eventsFitPhrase(source) ||
    !eventsFitPhrase(target) ||
    !results.every((result) => result.frames.every(eventsFitPhrase))
  ) {
    addError(errors, path, "all events must remain inside the declared phrase");
    return undefined;
  }

  return {
    id,
    title,
    sourceName,
    targetName,
    tradition,
    description,
    phraseBeats,
    bpm,
    source,
    target,
    candidatePoolSize,
    frontierSize,
    results: results as RhythmBlendResults,
  };
};

export const parseRhythmBlendCollection = (raw: unknown): RhythmBlendParseResult => {
  const errors: string[] = [];
  if (!Array.isArray(raw)) {
    return { status: "error", errors: ["examples: expected an array"] };
  }
  const parsed = raw.map((entry, index) => parseExample(entry, index, errors));
  const examples = parsed.filter((entry): entry is RhythmBlendExample => entry !== undefined);

  const seenIds = new Set<string>();
  examples.forEach((example, index) => {
    if (seenIds.has(example.id)) {
      errors.push(`examples[${index}].id: duplicate id ${example.id}`);
    }
    seenIds.add(example.id);
  });

  if (examples.length !== 6) {
    errors.push(`examples: expected exactly 6 examples, found ${examples.length}`);
  }
  return errors.length > 0
    ? { status: "error", errors }
    : { status: "ready", examples };
};
