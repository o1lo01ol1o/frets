import { useCallback, useEffect, useRef, useState } from "react";
import type { MidiOut } from "jzz";
import type { RenderedChordEvent } from "./PianoRollView";
import { openWebAudioMidiOut } from "./midiSynth";

const MIN_MIDI = 0;
const MAX_MIDI = 127;
const MIN_CHANNEL = 0;
const MAX_CHANNEL = 15;

const clampInteger = (value: number, minimum: number, maximum: number): number =>
  Math.max(minimum, Math.min(maximum, Math.round(value)));

export type MidiRollSequence = Readonly<{
  id: string;
  label: string;
  events: readonly RenderedChordEvent[];
  totalSeconds: number;
  channel: number;
  program: number;
  velocity: number;
}>;

export type MidiRollPlaybackState =
  | Readonly<{ status: "idle" }>
  | Readonly<{ status: "opening"; sequenceId: string; label: string }>
  | Readonly<{
      status: "playing";
      sequenceId: string;
      label: string;
      progress: number;
    }>
  | Readonly<{ status: "error"; message: string }>;

type ActivePlayback = {
  generation: number;
  timers: number[];
  animationFrame: number | null;
  startedAt: number;
  output: MidiOut;
  activeNotes: Map<string, Readonly<{ channel: number; note: number; count: number }>>;
};

const noteKey = (channel: number, note: number): string => `${channel}:${note}`;

const releaseAll = (active: ActivePlayback): void => {
  active.timers.forEach((timer) => window.clearTimeout(timer));
  if (active.animationFrame != null) window.cancelAnimationFrame(active.animationFrame);
  active.activeNotes.forEach(({ channel, note }) => {
    try {
      active.output.noteOff(channel, note);
    } catch {
      // The output is observationally silent even if it closed first.
    }
  });
  active.activeNotes.clear();
};

export const useMidiRollPlayback = () => {
  const mountedRef = useRef(true);
  const outputRef = useRef<MidiOut | null>(null);
  const outputPromiseRef = useRef<Promise<MidiOut> | null>(null);
  const activeRef = useRef<ActivePlayback | null>(null);
  const generationRef = useRef(0);
  const [playback, setPlayback] = useState<MidiRollPlaybackState>({ status: "idle" });

  const ensureOutput = useCallback((): Promise<MidiOut> => {
    if (outputRef.current) return Promise.resolve(outputRef.current);
    if (outputPromiseRef.current) return outputPromiseRef.current;
    const pending = openWebAudioMidiOut()
      .then((output) => {
        if (!mountedRef.current) {
          output.close();
          throw new Error("MIDI player was closed before the output opened.");
        }
        outputRef.current = output;
        outputPromiseRef.current = null;
        return output;
      })
      .catch((reason: unknown) => {
        outputPromiseRef.current = null;
        throw reason;
      });
    outputPromiseRef.current = pending;
    return pending;
  }, []);

  const stop = useCallback(() => {
    generationRef.current += 1;
    const active = activeRef.current;
    if (active) releaseAll(active);
    activeRef.current = null;
    setPlayback({ status: "idle" });
  }, []);

  const play = useCallback(
    async (sequence: MidiRollSequence): Promise<void> => {
      stop();
      const generation = generationRef.current;
      setPlayback({ status: "opening", sequenceId: sequence.id, label: sequence.label });

      try {
        const output = await ensureOutput();
        if (generation !== generationRef.current) return;

        const totalSeconds = Math.max(0.05, sequence.totalSeconds);
        const defaultChannel = clampInteger(sequence.channel, MIN_CHANNEL, MAX_CHANNEL);
        const program = clampInteger(sequence.program, MIN_MIDI, MAX_MIDI);
        const velocity = clampInteger(sequence.velocity, 1, MAX_MIDI);
        const channels = new Set<number>([defaultChannel]);
        sequence.events.forEach((event) => {
          channels.add(clampInteger(event.midiChannel ?? defaultChannel, MIN_CHANNEL, MAX_CHANNEL));
        });
        channels.forEach((channel) => output.program(channel, program));
        const active: ActivePlayback = {
          generation,
          timers: [],
          animationFrame: null,
          startedAt: performance.now(),
          output,
          activeNotes: new Map(),
        };
        activeRef.current = active;

        const queue = (delaySeconds: number, action: () => void): void => {
          const timer = window.setTimeout(() => {
            active.timers = active.timers.filter((candidate) => candidate !== timer);
            if (activeRef.current?.generation === generation) action();
          }, Math.max(0, delaySeconds * 1000));
          active.timers.push(timer);
        };

        sequence.events.forEach((event) => {
          const onset = Math.max(0, event.onsetSeconds);
          const duration = Math.max(0.01, event.durationSeconds);
          const channel = clampInteger(
            event.midiChannel ?? defaultChannel,
            MIN_CHANNEL,
            MAX_CHANNEL,
          );
          const eventVelocity = clampInteger(event.velocity ?? velocity, 1, MAX_MIDI);
          event.midiNotes.forEach((rawNote) => {
            const note = clampInteger(rawNote, MIN_MIDI, MAX_MIDI);
            const key = noteKey(channel, note);
            queue(onset, () => {
              const previous = active.activeNotes.get(key);
              active.activeNotes.set(key, {
                channel,
                note,
                count: (previous?.count ?? 0) + 1,
              });
              try {
                output.noteOn(channel, note, eventVelocity);
              } catch {
                // A closed output is released by the transport's stop path.
              }
            });
            queue(onset + duration, () => {
              const previous = active.activeNotes.get(key);
              if (!previous || previous.count <= 1) {
                active.activeNotes.delete(key);
                try {
                  output.noteOff(channel, note);
                } catch {
                  // A closed output is already silent.
                }
              } else {
                active.activeNotes.set(key, { ...previous, count: previous.count - 1 });
              }
            });
          });
        });

        const updateProgress = (): void => {
          if (activeRef.current?.generation !== generation) return;
          const elapsed = (performance.now() - active.startedAt) / 1000;
          const progress = Math.max(0, Math.min(1, elapsed / totalSeconds));
          setPlayback({
            status: "playing",
            sequenceId: sequence.id,
            label: sequence.label,
            progress,
          });
          if (progress < 1) {
            active.animationFrame = window.requestAnimationFrame(updateProgress);
          }
        };

        setPlayback({
          status: "playing",
          sequenceId: sequence.id,
          label: sequence.label,
          progress: 0,
        });
        active.animationFrame = window.requestAnimationFrame(updateProgress);
        queue(totalSeconds, () => {
          releaseAll(active);
          activeRef.current = null;
          setPlayback({ status: "idle" });
        });
      } catch (reason) {
        if (generation !== generationRef.current) return;
        const message = reason instanceof Error ? reason.message : "MIDI playback could not start.";
        setPlayback({ status: "error", message });
      }
    },
    [ensureOutput, stop],
  );

  useEffect(() => {
    mountedRef.current = true;
    return () => {
      mountedRef.current = false;
      generationRef.current += 1;
      const active = activeRef.current;
      if (active) releaseAll(active);
      activeRef.current = null;
      try {
        outputRef.current?.close();
      } catch {
        // Closing an already-closed MIDI output is observationally complete.
      }
      outputRef.current = null;
    };
  }, []);

  return { playback, play, stop };
};
