import JZZ, { type MidiOut } from "jzz";
import TinyDefault, { Tiny as TinyNamed } from "jzz-synth-tiny";

const TinyInitializer = typeof TinyNamed === "function" ? TinyNamed : TinyDefault;

let tinySynthInitialized = false;

const initializeTinySynth = (): void => {
  if (tinySynthInitialized) return;
  TinyInitializer(JZZ);
  try {
    JZZ.synth.Tiny.register("Web Audio");
  } catch {
    // Registration is process-global and may already have happened.
  }
  tinySynthInitialized = true;
};

const describeMidiError = (reason: unknown): string => {
  if (typeof reason === "string") return reason;
  if (reason instanceof Error) return reason.message;
  return "Unable to open MIDI output";
};

/** Open the app's canonical in-browser JZZ Tiny output, falling back to JZZ's default output. */
export const openWebAudioMidiOut = (): Promise<MidiOut> => {
  try {
    initializeTinySynth();
  } catch (reason) {
    return Promise.reject(new Error(describeMidiError(reason)));
  }

  const engine = JZZ();
  const attempts: Array<string | undefined> = ["Web Audio", undefined];

  return new Promise<MidiOut>((resolve, reject) => {
    let attemptIndex = 0;
    let lastError: unknown = null;

    const tryNext = (): void => {
      if (attemptIndex >= attempts.length) {
        reject(new Error(describeMidiError(lastError)));
        return;
      }
      const name = attempts[attemptIndex++];
      const opener = name ? engine.openMidiOut(name) : engine.openMidiOut();
      opener
        .or((reason) => {
          lastError = reason;
          tryNext();
        })
        .and(function (this: MidiOut) {
          resolve(this);
        });
    };

    tryNext();
  });
};
