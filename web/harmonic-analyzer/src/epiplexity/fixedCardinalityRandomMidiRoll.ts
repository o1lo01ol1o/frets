import type { MidiRollSequence } from "../useMidiRollPlayback";
import { voiceBeatEventsToMidiRoll, type VoiceFrameMidiRoll } from "./harmonyMidiRoll";
import type { FixedCardinalityRandomCorpus, FixedCardinalityResult } from "./fixedCardinalityRandomData";
import { unconstrainedTenChordPlaybackVoices } from "./unconstrainedTenChordMidiRoll";

export type FixedCardinalityRandomMidiRoll = VoiceFrameMidiRoll & Readonly<{
  chordCount: 10;
}>;

export const fixedCardinalityResultToMidiRoll = (
  corpus: FixedCardinalityRandomCorpus,
  cardinality: number,
  result: FixedCardinalityResult,
): FixedCardinalityRandomMidiRoll => ({
  ...voiceBeatEventsToMidiRoll(
    `fixed-k${cardinality}-${result.canonicalPathId}`,
    "Fixed-cardinality listening candidate",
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

export const fixedCardinalityPairToMidiRoll = (
  corpus: FixedCardinalityRandomCorpus,
  cardinality: number,
  first: FixedCardinalityResult,
  second: FixedCardinalityResult,
): MidiRollSequence => {
  const firstSequence = fixedCardinalityResultToMidiRoll(corpus, cardinality, first).sequence;
  const secondSequence = fixedCardinalityResultToMidiRoll(corpus, cardinality, second).sequence;
  const gapSeconds = 0.8;
  return {
    ...firstSequence,
    id: `fixed-k${cardinality}-${first.canonicalPathId}-versus-${second.canonicalPathId}`,
    label: "Adjacent fixed-cardinality candidates A then B",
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
