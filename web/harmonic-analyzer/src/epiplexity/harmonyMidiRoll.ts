import type { BeatGrid, RenderedChordEvent } from "../PianoRollView";
import type {
  HarmonicBlendResult,
  HarmonicBlendSearch,
  HarmonyVoice,
} from "./harmonyData";
import type { MidiRollSequence } from "../useMidiRollPlayback";

const MELODIC_CHANNELS = [0, 1, 2, 3, 4, 5, 6, 7, 8, 10, 11, 12, 13, 14, 15] as const;
const DEFAULT_CHANNEL = MELODIC_CHANNELS[0];
const DRAWBAR_ORGAN_PROGRAM = 16;
const DEFAULT_VELOCITY = 84;
const BEATS_PER_BAR = 4;
const SUBDIVISIONS_PER_BEAT = 2;
const VOICE_COLORS = [
  "var(--harmony-voice-1)",
  "var(--harmony-voice-2)",
  "var(--harmony-voice-3)",
  "var(--harmony-voice-4)",
  "var(--harmony-voice-5)",
  "var(--harmony-voice-6)",
  "var(--harmony-voice-7)",
  "var(--harmony-voice-8)",
] as const;

export type VoiceFrameMidiRoll = Readonly<{
  sequence: MidiRollSequence;
  beatGrid: BeatGrid;
}>;

export type HarmonyMidiRoll = VoiceFrameMidiRoll & Readonly<{
  barCount: 6;
  transitionBars: readonly [3, 4];
  transitionFrameIndices: readonly [3, 6];
}>;

export const harmonyPlaybackBars = (
  search: HarmonicBlendSearch,
  result: HarmonicBlendResult,
): readonly (readonly HarmonyVoice[])[] => [
  search.source.voices,
  search.source.voices,
  result.transitionFrames[0],
  result.transitionFrames[1],
  search.target.voices,
  search.target.voices,
];

const regularStarts = (end: number, step: number): number[] =>
  Array.from({ length: Math.floor(end / step) + 1 }, (_, index) => index * step);

export type VoiceBeatEvent = Readonly<{
  onsetBeats: number;
  durationBeats: number;
  voices: readonly HarmonyVoice[];
  velocity?: number;
  gateRatio?: number;
}>;

export const voiceBeatEventsToMidiRoll = (
  id: string,
  label: string,
  beatEvents: readonly VoiceBeatEvent[],
  totalBeats: number,
  bpm: number,
): VoiceFrameMidiRoll => {
  const boundedBpm = Math.max(40, Math.min(220, bpm));
  const secondsPerBeat = 60 / boundedBpm;
  const totalSeconds = totalBeats * secondsPerBeat;
  const events: RenderedChordEvent[] = beatEvents.flatMap((event) =>
    event.voices.map((voice, voiceIndex) => ({
      onsetSeconds: event.onsetBeats * secondsPerBeat,
      durationSeconds: Math.max(
        0.01,
        event.durationBeats
          * secondsPerBeat
          * Math.max(0.01, Math.min(1, event.gateRatio ?? 0.92)),
      ),
      midiNotes: [voice.midi],
      midiChannel: MELODIC_CHANNELS[voiceIndex % MELODIC_CHANNELS.length],
      velocity: event.velocity,
      color: VOICE_COLORS[voiceIndex % VOICE_COLORS.length],
    })),
  );
  return {
    sequence: {
      id,
      label,
      events,
      totalSeconds,
      channel: DEFAULT_CHANNEL,
      program: DRAWBAR_ORGAN_PROGRAM,
      velocity: DEFAULT_VELOCITY,
    },
    beatGrid: {
      tempoBpm: boundedBpm,
      meterBeats: BEATS_PER_BAR,
      meterBeatUnit: 4,
      startOffsetSeconds: 0,
      measureStarts: regularStarts(
        Math.max(0, totalBeats - BEATS_PER_BAR),
        BEATS_PER_BAR,
      ).map((beat) => beat * secondsPerBeat),
      beatStarts: regularStarts(totalBeats, 1).map((beat) => beat * secondsPerBeat),
      subdivisionStarts: regularStarts(totalBeats, 1 / SUBDIVISIONS_PER_BEAT).map(
        (beat) => beat * secondsPerBeat,
      ),
      subdivisionsPerBeat: SUBDIVISIONS_PER_BEAT,
    },
  };
};

export const voiceFramesToMidiRoll = (
  id: string,
  label: string,
  playbackBars: readonly (readonly HarmonyVoice[])[],
  bpm: number,
): VoiceFrameMidiRoll =>
  voiceBeatEventsToMidiRoll(
    id,
    label,
    playbackBars.map((voices, barIndex) => ({
      onsetBeats: barIndex * BEATS_PER_BAR,
      durationBeats: BEATS_PER_BAR,
      voices,
    })),
    playbackBars.length * BEATS_PER_BAR,
    bpm,
  );

export const harmonyResultToMidiRoll = (
  search: HarmonicBlendSearch,
  result: HarmonicBlendResult,
  bpm: number,
): HarmonyMidiRoll => ({
  ...voiceFramesToMidiRoll(
    result.id,
    `${search.title}, epiplexity result ${result.ordinal} of ${search.results.length}`,
    harmonyPlaybackBars(search, result),
    bpm,
  ),
  barCount: 6,
  transitionBars: [3, 4],
  transitionFrameIndices: [3, 6],
});

export const harmonyPairToMidiRoll = (
  search: HarmonicBlendSearch,
  first: HarmonicBlendResult,
  second: HarmonicBlendResult,
  bpm: number,
): MidiRollSequence => {
  const firstRoll = harmonyResultToMidiRoll(search, first, bpm).sequence;
  const secondRoll = harmonyResultToMidiRoll(search, second, bpm).sequence;
  const gapSeconds = 0.8;
  return {
    id: `${first.id}-versus-${second.id}`,
    label: `${search.title}, adjacent results ${first.ordinal} and ${second.ordinal}`,
    events: [
      ...firstRoll.events,
      ...secondRoll.events.map((event) => ({
        ...event,
        onsetSeconds: event.onsetSeconds + firstRoll.totalSeconds + gapSeconds,
      })),
    ],
    totalSeconds: firstRoll.totalSeconds + gapSeconds + secondRoll.totalSeconds,
    channel: DEFAULT_CHANNEL,
    program: DRAWBAR_ORGAN_PROGRAM,
    velocity: DEFAULT_VELOCITY,
  };
};

export const harmonyCollectionToMidiRoll = (
  rolls: readonly HarmonyMidiRoll[],
  gapSeconds = 0.8,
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
    id: "harmony-collection",
    label: "the lowest-epiplexity result from all eight harmony searches",
    events,
    totalSeconds: Math.max(0.05, cursor - Math.max(0, gapSeconds)),
    channel: DEFAULT_CHANNEL,
    program: DRAWBAR_ORGAN_PROGRAM,
    velocity: DEFAULT_VELOCITY,
  };
};
