import { bachCandidateToMidiRoll, type BachDurationMidiRoll } from "./bachDurationWindowCemMidiRoll";
import type { BachV8ZeroRestCandidate } from "./bachV8ZeroRestSchema";

export const bachV8ZeroRestCandidateToMidiRoll = (
  candidate: BachV8ZeroRestCandidate,
  bpm: number,
): BachDurationMidiRoll => {
  const roll = bachCandidateToMidiRoll(
    { percent: 50 },
    { candidateId: candidate.candidateId, island: 0, score: candidate.score },
    bpm,
  );
  const label = candidate.kind === "actual"
    ? "actual Bach continuation"
    : `zero-rest control ${(candidate.controlIndex ?? 0) + 1}`;
  return {
    ...roll,
    sequence: {
      ...roll.sequence,
      label,
    },
  };
};
