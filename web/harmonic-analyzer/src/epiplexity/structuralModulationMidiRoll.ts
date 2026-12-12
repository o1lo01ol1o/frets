import type { MidiRollSequence } from "../useMidiRollPlayback";
import { voiceBeatEventsToMidiRoll, type VoiceFrameMidiRoll } from "./harmonyMidiRoll";
import type {
  StructuralModulationResult,
  StructuralModulationSearch,
} from "./structuralModulationData";

export type StructuralModulationMidiRoll = VoiceFrameMidiRoll & Readonly<{
  chordCount: number;
}>;

export const structuralPlaybackChords = (
  result: StructuralModulationResult,
): readonly (readonly import("./harmonyData").HarmonyVoice[])[] => {
  // The checked boundary proves that these are ordered, harmonically distinct
  // source → preparation → turning → cadence → target frames.
  return result.frames.map(({ voices }) => voices);
};

export const structuralResultToMidiRoll = (
  search: StructuralModulationSearch,
  result: StructuralModulationResult,
  bpm: number,
): StructuralModulationMidiRoll => ({
  ...voiceBeatEventsToMidiRoll(
    result.id,
    `${search.title}, structural result ${result.ordinal} of ${search.results.length}`,
    structuralPlaybackChords(result).map((voices, chordIndex) => ({
      onsetBeats: chordIndex,
      durationBeats: 1,
      voices,
      gateRatio: 1,
    })),
    result.frames.length,
    bpm,
  ),
  chordCount: result.frames.length,
});

export const structuralPairToMidiRoll = (
  search: StructuralModulationSearch,
  first: StructuralModulationResult,
  second: StructuralModulationResult,
  bpm: number,
): MidiRollSequence => {
  const firstSequence = structuralResultToMidiRoll(search, first, bpm).sequence;
  const secondSequence = structuralResultToMidiRoll(search, second, bpm).sequence;
  const gapSeconds = 0.8;
  return {
    ...firstSequence,
    id: `${first.id}-versus-${second.id}`,
    label: `${search.title}, adjacent structural results ${first.ordinal} and ${second.ordinal}`,
    events: [
      ...firstSequence.events,
      ...secondSequence.events.map((event) => ({
        ...event,
        onsetSeconds: event.onsetSeconds + firstSequence.totalSeconds + gapSeconds,
      })),
    ],
    totalSeconds: firstSequence.totalSeconds + gapSeconds + secondSequence.totalSeconds,
  };
};
