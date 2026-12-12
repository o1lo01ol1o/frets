import type { BeatGrid, RenderedChordEvent } from "../PianoRollView";
import type { MidiRollSequence } from "../useMidiRollPlayback";
import type { BachCheckedScore } from "./bachDurationWindowCemData";

const SOURCE_DURATION_WHOLE_NOTES = 2;
const PIANO_PROGRAM = 0;
const SOURCE_COLOR = "#2563eb";
const CONTINUATION_COLOR = "#d97706";
const MELODIC_CHANNELS = [0, 1, 2, 3, 4, 5, 6, 7, 8, 10, 11, 12, 13, 14, 15] as const;

export type BachDurationMidiRoll = Readonly<{
  sequence: MidiRollSequence;
  beatGrid: BeatGrid;
  sourceTotalSeconds: number;
}>;

type PlayableBachWindow = Readonly<{ percent: number }>;
type PlayableBachCandidate = Readonly<{
  candidateId: string;
  island: number;
  score: BachCheckedScore;
}>;

const regularStarts = (exclusiveEnd: number, step: number): number[] => {
  if (!Number.isFinite(exclusiveEnd) || exclusiveEnd <= 0 || !Number.isFinite(step) || step <= 0) return [];
  const count = Math.ceil(exclusiveEnd / step);
  return Array.from({ length: count }, (_, index) => index * step).filter((value) => value < exclusiveEnd - 1e-9);
};

export const bachCandidateToMidiRoll = (
  window: PlayableBachWindow,
  candidate: PlayableBachCandidate,
  bpm: number,
): BachDurationMidiRoll => {
  const boundedBpm = Math.max(40, Math.min(220, bpm));
  const secondsPerBeat = 60 / boundedBpm;
  const secondsPerWhole = 4 * secondsPerBeat;
  const totalBeats = candidate.score.end.value * 4;
  const totalSeconds = candidate.score.end.value * secondsPerWhole;
  const sourceTotalSeconds = SOURCE_DURATION_WHOLE_NOTES * secondsPerWhole;

  const events: RenderedChordEvent[] = candidate.score.voices.flatMap((voice) =>
    voice.spans.flatMap((span): readonly RenderedChordEvent[] => {
      if (span.cell.kind === "rest") return [];
      const onsetSeconds = span.onset.value * secondsPerWhole;
      return [{
        onsetSeconds,
        durationSeconds: span.duration.value * secondsPerWhole,
        midiNotes: [span.cell.pitch],
        midiChannel: MELODIC_CHANNELS[voice.voice % MELODIC_CHANNELS.length],
        velocity: Math.max(1, Math.min(127, Math.round(span.cell.loudness.value * 127))),
        color: span.onset.value < SOURCE_DURATION_WHOLE_NOTES ? SOURCE_COLOR : CONTINUATION_COLOR,
      }];
    }),
  );

  return {
    sequence: {
      id: candidate.candidateId,
      label: `${window.percent}% Bach forward-window candidate from island ${candidate.island + 1}`,
      events,
      totalSeconds,
      channel: 0,
      program: PIANO_PROGRAM,
      velocity: 96,
    },
    beatGrid: {
      tempoBpm: boundedBpm,
      meterBeats: 4,
      meterBeatUnit: 4,
      startOffsetSeconds: 0,
      measureStarts: regularStarts(totalBeats, 4).map((beat) => beat * secondsPerBeat),
      beatStarts: regularStarts(totalBeats, 1).map((beat) => beat * secondsPerBeat),
      subdivisionStarts: regularStarts(totalBeats, 0.25).map((beat) => beat * secondsPerBeat),
      subdivisionsPerBeat: 4,
    },
    sourceTotalSeconds,
  };
};
