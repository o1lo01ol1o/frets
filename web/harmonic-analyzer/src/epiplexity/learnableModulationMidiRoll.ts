import type { MidiRollSequence } from "../useMidiRollPlayback";
import type { HarmonyVoice } from "./harmonyData";
import { voiceBeatEventsToMidiRoll, type VoiceFrameMidiRoll } from "./harmonyMidiRoll";
import type { LearnableChord, LearnableModulationCorpus, LearnableModulationResult } from "./learnableModulationData";

export type LearnableModulationMidiRoll = VoiceFrameMidiRoll & Readonly<{
  chordCount: 6;
}>;

export const learnablePlaybackVoices = (chord: LearnableChord): readonly HarmonyVoice[] =>
  chord.pitchClasses.map((pitchClass, index) => ({
    id: index,
    midi: 60 + pitchClass,
    role: { kind: "numbered", index },
  }));

export const learnableResultToMidiRoll = (
  corpus: LearnableModulationCorpus,
  result: LearnableModulationResult,
  bpm: number,
): LearnableModulationMidiRoll => ({
  ...voiceBeatEventsToMidiRoll(
    result.id,
    `Learnable modulation result ${result.ordinal} of ${corpus.results.length}`,
    result.path.chords.map((chord, chordIndex) => ({
      onsetBeats: chordIndex,
      durationBeats: corpus.experiment.durationBeatsPerChord,
      voices: learnablePlaybackVoices(chord),
      gateRatio: 1,
    })),
    6,
    bpm,
  ),
  chordCount: 6,
});

export const learnablePairToMidiRoll = (
  corpus: LearnableModulationCorpus,
  first: LearnableModulationResult,
  second: LearnableModulationResult,
  bpm: number,
): MidiRollSequence => {
  const firstSequence = learnableResultToMidiRoll(corpus, first, bpm).sequence;
  const secondSequence = learnableResultToMidiRoll(corpus, second, bpm).sequence;
  const gapSeconds = 0.8;
  return {
    ...firstSequence,
    id: `${first.id}-versus-${second.id}`,
    label: `Learnable modulation strata ${first.ordinal} and ${second.ordinal}`,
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
