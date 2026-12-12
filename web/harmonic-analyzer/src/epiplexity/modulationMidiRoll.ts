import { voiceFramesToMidiRoll, type VoiceFrameMidiRoll } from "./harmonyMidiRoll";
import type { ModulationBlendResult, ModulationBlendSearch } from "./modulationData";
import type { MidiRollSequence } from "../useMidiRollPlayback";

export type ModulationMidiRoll = VoiceFrameMidiRoll & Readonly<{
  barCount: 6;
  pivotBars: readonly [3, 4];
}>;

export const modulationResultToMidiRoll = (
  search: ModulationBlendSearch,
  result: ModulationBlendResult,
  bpm: number,
): ModulationMidiRoll => {
  const [source, firstPivot, secondPivot, target] = result.frames;
  return {
    ...voiceFramesToMidiRoll(
      result.id,
      `${search.title}, epiplexity result ${result.ordinal} of ${search.results.length}`,
      [source, source, firstPivot, secondPivot, target, target],
      bpm,
    ),
    barCount: 6,
    pivotBars: [3, 4],
  };
};

export const modulationPairToMidiRoll = (
  search: ModulationBlendSearch,
  first: ModulationBlendResult,
  second: ModulationBlendResult,
  bpm: number,
): MidiRollSequence => {
  const firstSequence = modulationResultToMidiRoll(search, first, bpm).sequence;
  const secondSequence = modulationResultToMidiRoll(search, second, bpm).sequence;
  const gapSeconds = 0.8;
  return {
    ...firstSequence,
    id: `${first.id}-versus-${second.id}`,
    label: `${search.title}, adjacent results ${first.ordinal} and ${second.ordinal}`,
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
