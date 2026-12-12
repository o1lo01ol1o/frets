import type { MidiRollSequence } from "../useMidiRollPlayback";
import type { HarmonyVoice } from "./harmonyData";
import { voiceBeatEventsToMidiRoll, type VoiceFrameMidiRoll } from "./harmonyMidiRoll";
import type {
  TenChord,
  TenChordArmKind,
  TenChordResult,
  UnconstrainedTenChordCorpus,
} from "./unconstrainedTenChordData";

export type UnconstrainedTenChordMidiRoll = VoiceFrameMidiRoll & Readonly<{
  chordCount: 10;
}>;

export const unconstrainedTenChordPlaybackVoices = (chord: TenChord): readonly HarmonyVoice[] =>
  chord.pitchClasses.map((pitchClass, index) => ({
    id: index,
    midi: 60 + pitchClass,
    role: { kind: "numbered", index },
  }));

export const unconstrainedTenChordResultToMidiRoll = (
  corpus: UnconstrainedTenChordCorpus,
  arm: TenChordArmKind,
  result: TenChordResult,
): UnconstrainedTenChordMidiRoll => ({
  ...voiceBeatEventsToMidiRoll(
    `${arm}-${result.canonicalPathId}`,
    "Ten-chord listening candidate",
    result.path.chords.map((chord, chordIndex) => ({
      onsetBeats: chordIndex,
      durationBeats: corpus.experiment.durationBeatsPerChord,
      voices: unconstrainedTenChordPlaybackVoices(chord),
      gateRatio: 1,
    })),
    10,
    corpus.experiment.bpm,
  ),
  chordCount: 10,
});

export const unconstrainedTenChordPairToMidiRoll = (
  corpus: UnconstrainedTenChordCorpus,
  arm: TenChordArmKind,
  first: TenChordResult,
  second: TenChordResult,
): MidiRollSequence => {
  const firstSequence = unconstrainedTenChordResultToMidiRoll(corpus, arm, first).sequence;
  const secondSequence = unconstrainedTenChordResultToMidiRoll(corpus, arm, second).sequence;
  const gapSeconds = 0.8;
  return {
    ...firstSequence,
    id: `${arm}-${first.canonicalPathId}-versus-${second.canonicalPathId}`,
    label: "Adjacent ten-chord candidates A then B",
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
