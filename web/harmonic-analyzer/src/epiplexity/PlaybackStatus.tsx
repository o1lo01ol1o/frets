import type { MidiRollPlaybackState } from "../useMidiRollPlayback";

export const formatPercentile = (percentile: number): string => {
  const rounded = Math.round(percentile * 100);
  const remainder100 = rounded % 100;
  const suffix =
    remainder100 >= 11 && remainder100 <= 13
      ? "th"
      : rounded % 10 === 1
        ? "st"
        : rounded % 10 === 2
          ? "nd"
          : rounded % 10 === 3
            ? "rd"
            : "th";
  return `${rounded}${suffix} percentile`;
};

export const PlaybackNotice = ({ playback }: { playback: MidiRollPlaybackState }) => {
  switch (playback.status) {
    case "idle":
      return <span>Ready. Open a search and compare generated results.</span>;
    case "opening":
      return <span>Opening the Web Audio MIDI output for {playback.label}…</span>;
    case "error":
      return <span className="lab-status__error rhythm-status__error">MIDI error: {playback.message}</span>;
    case "playing":
      return <span>Playing {playback.label}…</span>;
  }
};

export const isActiveSequence = (
  playback: MidiRollPlaybackState,
  sequenceId: string,
): boolean =>
  (playback.status === "opening" || playback.status === "playing") &&
  playback.sequenceId === sequenceId;

export const sequenceProgress = (
  playback: MidiRollPlaybackState,
  sequenceId: string,
): number =>
  playback.status === "playing" && playback.sequenceId === sequenceId
    ? playback.progress
    : 0;
