import { voiceBeatEventsToMidiRoll, type VoiceFrameMidiRoll } from "./harmonyMidiRoll";
import type { JointFactorialCell } from "./jointFactorialData";

const accentVelocity = (accent: "unaccented" | "secondary" | "primary"): number => {
  switch (accent) {
    case "unaccented": return 66;
    case "secondary": return 82;
    case "primary": return 98;
  }
};

export const jointFactorialCellToMidiRoll = (
  cell: JointFactorialCell,
  bpm: number,
): VoiceFrameMidiRoll => {
  const barFrames = [
    cell.pitchFrames[0]!,
    cell.pitchFrames[0]!,
    cell.transitionFrames[0],
    cell.transitionFrames[1],
    cell.pitchFrames[8]!,
    cell.pitchFrames[8]!,
  ];
  return voiceBeatEventsToMidiRoll(
    cell.id,
    `${cell.pitchLevel} pitch complexity with ${cell.rhythmLevel} rhythm complexity`,
    barFrames.flatMap((voices, barIndex) =>
      cell.rhythmSpans.map((span) => ({
        onsetBeats: barIndex * 4 + span.onset.value,
        durationBeats: span.duration.value,
        voices,
        velocity: accentVelocity(span.accent),
      })),
    ),
    24,
    bpm,
  );
};
