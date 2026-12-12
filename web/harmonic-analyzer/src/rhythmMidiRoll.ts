import type { BeatGrid, RenderedChordEvent } from "./PianoRollView";
import type { RhythmBlendExample, RhythmBlendResult, RhythmEvent } from "./rhythmBlendData";
import type { MidiRollSequence } from "./useMidiRollPlayback";

const MELODIC_CHANNELS = [0, 1, 2, 3, 4, 5, 6, 7, 8, 10, 11, 12, 13, 14, 15] as const;
const DEFAULT_MELODIC_CHANNEL = MELODIC_CHANNELS[0];
const DRAWBAR_ORGAN_PROGRAM = 16;
const SUSTAINED_NOTE = 60;
const DEFAULT_VELOCITY = 88;
const SUBDIVISIONS_PER_BEAT = 2;

export type RhythmMidiRoll = Readonly<{
  sequence: MidiRollSequence;
  beatGrid: BeatGrid;
  phraseSeconds: number;
  barCount: number;
  transitionBars: readonly [number, number];
  transitionFrameIndices: readonly [number, number];
}>;

const regularStarts = (end: number, step: number): number[] => {
  if (!Number.isFinite(end) || end < 0 || !Number.isFinite(step) || step <= 0) return [];
  return Array.from({ length: Math.floor(end / step) + 1 }, (_, index) => index * step);
};

/** Establish source and target twice, joined by two distinct interior path snapshots. */
export const resultPlaybackBars = (
  example: RhythmBlendExample,
  result: RhythmBlendResult,
): readonly (readonly RhythmEvent[])[] => [
  example.source,
  example.source,
  result.transitionFrames[0],
  result.transitionFrames[1],
  example.target,
  example.target,
];

/** Interpret one stratified search result with a duration-sensitive sustained organ voice. */
export const rhythmResultToMidiRoll = (
  example: RhythmBlendExample,
  result: RhythmBlendResult,
  bpm: number,
): RhythmMidiRoll => {
  const boundedBpm = Math.max(48, Math.min(220, bpm));
  const secondsPerBeat = 60 / boundedBpm;
  const phraseBeats = example.phraseBeats.value;
  const phraseSeconds = phraseBeats * secondsPerBeat;
  const playbackBars = resultPlaybackBars(example, result);
  const totalBeats = phraseBeats * playbackBars.length;
  const totalSeconds = totalBeats * secondsPerBeat;

  const events: RenderedChordEvent[] = playbackBars.flatMap((frame, frameIndex) =>
    frame.map((event, eventIndex) => ({
      onsetSeconds: (frameIndex * phraseBeats + event.onset.value) * secondsPerBeat,
      durationSeconds: event.duration.value * secondsPerBeat,
      midiNotes: [SUSTAINED_NOTE],
      // Distinct melodic channels preserve independent note-off times when
      // transformed durations overlap on the same displayed pitch.
      midiChannel: MELODIC_CHANNELS[eventIndex % MELODIC_CHANNELS.length],
    })),
  );

  const measureStarts = playbackBars.map((_, frameIndex) => frameIndex * phraseSeconds);
  const beatStarts = regularStarts(totalBeats, 1).map((beat) => beat * secondsPerBeat);
  const subdivisionStarts = regularStarts(totalBeats, 1 / SUBDIVISIONS_PER_BEAT).map(
    (beat) => beat * secondsPerBeat,
  );

  return {
    sequence: {
      id: result.id,
      label: `${example.title}, epiplexity result ${result.ordinal} of ${example.results.length}`,
      events,
      totalSeconds,
      channel: DEFAULT_MELODIC_CHANNEL,
      program: DRAWBAR_ORGAN_PROGRAM,
      velocity: DEFAULT_VELOCITY,
    },
    beatGrid: {
      tempoBpm: boundedBpm,
      meterBeats: phraseBeats,
      meterBeatUnit: 4,
      startOffsetSeconds: 0,
      measureStarts,
      beatStarts,
      subdivisionStarts,
      subdivisionsPerBeat: SUBDIVISIONS_PER_BEAT,
    },
    phraseSeconds,
    barCount: playbackBars.length,
    transitionBars: [3, 4],
    transitionFrameIndices: result.transitionFrameIndices,
  };
};

export const rhythmCollectionToMidiRoll = (
  rolls: readonly RhythmMidiRoll[],
  gapSeconds = 1,
): MidiRollSequence => {
  let cursor = 0;
  const events: RenderedChordEvent[] = [];

  rolls.forEach(({ sequence }) => {
    sequence.events.forEach((event) => {
      events.push({ ...event, onsetSeconds: event.onsetSeconds + cursor });
    });
    cursor += sequence.totalSeconds + Math.max(0, gapSeconds);
  });

  return {
    id: "collection",
    label: "the lowest-epiplexity result from all six searches",
    events,
    totalSeconds: Math.max(0.05, cursor - Math.max(0, gapSeconds)),
    channel: DEFAULT_MELODIC_CHANNEL,
    program: DRAWBAR_ORGAN_PROGRAM,
    velocity: DEFAULT_VELOCITY,
  };
};
