/**
 * Sending notes whose pitch may lie between two semitones.
 *
 * A pitch is a MIDI note number that may have a fraction: 64.14 is 14 cents above E4. The
 * backend computes every pitch; nothing here decides what a note is, only how it is sent.
 *
 * MIDI bends pitch for a whole channel, not for one note. An output is sent to in one of two
 * ways, and the sound is the same in both.
 *
 * Standard, what every synth assumes unless told:
 *
 *   - a whole-number pitch goes out on the channel asked for, exactly as an ordinary note;
 *   - any other pitch goes out as its nearest note on a channel bent by the difference, with
 *     a bend range of two semitones. Notes with the same bend share a channel. A new bend
 *     takes the channel that has been silent longest, so the dying sound of an earlier note
 *     is not retuned. When every channel is sounding, the note joins the channel whose bend
 *     is closest: it is then slightly out of tune, and nothing already sounding is cut off
 *     or retuned.
 *
 *   Channel 10 is left alone (drums on most synths), and so is any channel that ordinary
 *   notes have been sent on.
 *
 * MPE, for a receiver that treats channels 2 to 16 as one instrument:
 *
 *   - every note asked for on the first channel gets a channel of its own, the one silent
 *     longest, with a bend range of 48 semitones;
 *   - a pitch goes out as the note equal temperament gives it (`rememberKeys`), with the
 *     whole distance as its bend, so a receiver that ignores the bend plays the tempered
 *     chord. A pitch with no such note, or one out of the bend's reach, goes out as its
 *     nearest note;
 *   - when all fifteen channels are sounding, the note shares one: the channel, and the note
 *     number on it, that come closest to its pitch.
 */

/** The part of a MIDI output this module uses. */
export type NoteOutput = {
  noteOn(channel: number, note: number, velocity: number): unknown;
  noteOff(channel: number, note: number): unknown;
  control(channel: number, controller: number, value: number): unknown;
  pitchBend(channel: number, value: number): unknown;
};

/** How tuned notes are sent to an output. */
export type TuningScheme = "standard" | "mpe";

/** Standard: channels a bent note may use, all but the first and the drum channel. */
const BEND_CHANNELS: readonly number[] = [1, 2, 3, 4, 5, 6, 7, 8, 10, 11, 12, 13, 14, 15];
/** MPE: the channels notes use, all but the first, which speaks for the whole instrument. */
const MPE_CHANNELS: readonly number[] = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15];
const MPE_MASTER_CHANNEL = 0;

/** The bend range each scheme sets, in semitones either way. */
const BEND_RANGE_SEMITONES: Record<TuningScheme, number> = { standard: 2, mpe: 48 };
const BEND_CENTRE = 8192;

type TunedChannel = {
  channel: number;
  /** The bend the channel is set to, in bend steps from the centre; null before first use. */
  bend: number | null;
  /** How many notes are sounding on it. */
  sounding: number;
  /** When it last fell silent or was last used, as a count that only grows. */
  lastUsed: number;
  /** Whether ordinary notes use this channel, which takes it out of use here. */
  ordinary: boolean;
};

type Voice = {
  tuned: TunedChannel;
  /** The note number it was sent as. */
  note: number;
  /** How many times this pitch was started without being stopped. */
  count: number;
};

type OutputState = {
  scheme: TuningScheme;
  channels: TunedChannel[];
  voices: Map<string, Voice>;
  clock: number;
  /** Whether the output has been told its channels are one MPE instrument. */
  zoneDeclared: boolean;
};

const states = new WeakMap<object, OutputState>();

const freshChannels = (scheme: TuningScheme): TunedChannel[] =>
  (scheme === "mpe" ? MPE_CHANNELS : BEND_CHANNELS).map((channel) => ({
    channel,
    bend: null,
    sounding: 0,
    lastUsed: 0,
    ordinary: false
  }));

const stateOf = (out: NoteOutput): OutputState => {
  let state = states.get(out);
  if (!state) {
    state = {
      scheme: "standard",
      channels: freshChannels("standard"),
      voices: new Map(),
      clock: 0,
      zoneDeclared: false
    };
    states.set(out, state);
  }
  return state;
};

const keepOnKeyboard = (pitch: number): number => Math.max(0, Math.min(127, pitch));

/** A pitch to a hundred-thousandth of a semitone, as a whole number. */
const pitchId = (pitch: number): number => Math.round(pitch * 100000);

/** The note equal temperament gives each pitch the backend has named, by pitch. */
const knownKeys = new Map<number, number>();

/**
 * Remember the note equal temperament gives each pitch, as the backend reports it. It decides
 * only which note number an MPE receiver is sent; the bend makes up the difference, so the
 * sound does not depend on it.
 */
export const rememberKeys = (pairs: Iterable<readonly [number, number]>): void => {
  for (const [pitch, key] of pairs) {
    if (Number.isFinite(pitch) && Number.isInteger(key)) {
      knownKeys.set(pitchId(pitch), key);
    }
  }
};

/** The note equal temperament gives a pitch, when the backend has named it; else the nearest. */
export const keyOf = (pitch: number): number => knownKeys.get(pitchId(pitch)) ?? Math.round(pitch);

/** A pitch as its nearest note and the bend that reaches it, in Standard bend steps. */
export const splitPitch = (pitch: number): { note: number; bend: number } => {
  const kept = keepOnKeyboard(pitch);
  const note = Math.round(kept);
  const bend = Math.round(((kept - note) / BEND_RANGE_SEMITONES.standard) * BEND_CENTRE);
  return { note, bend };
};

const mpeBendFrom = (note: number, pitch: number): number =>
  Math.max(
    -BEND_CENTRE,
    Math.min(
      BEND_CENTRE - 1,
      Math.round(((pitch - note) / BEND_RANGE_SEMITONES.mpe) * BEND_CENTRE)
    )
  );

const mpeBendSemitones = (bend: number): number =>
  (bend * BEND_RANGE_SEMITONES.mpe) / BEND_CENTRE;

/** A pitch as the note an MPE receiver is sent and its bend, in MPE bend steps. */
export const splitPitchMpe = (pitch: number): { note: number; bend: number } => {
  const kept = keepOnKeyboard(pitch);
  const key = keyOf(kept);
  const reachable =
    key >= 0 && key <= 127 && Math.abs(kept - key) <= BEND_RANGE_SEMITONES.mpe;
  const note = reachable ? key : Math.round(kept);
  return { note, bend: mpeBendFrom(note, kept) };
};

const voiceKey = (channel: number, pitch: number): string => `${channel}:${pitchId(pitch)}`;

/** Registered parameter `parameter` set to `value`, then the parameter closed. */
const setParameter = (out: NoteOutput, channel: number, parameter: number, value: number): void => {
  out.control(channel, 101, 0);
  out.control(channel, 100, parameter);
  out.control(channel, 6, value);
  out.control(channel, 38, 0);
  out.control(channel, 101, 127);
  out.control(channel, 100, 127);
};

const setBend = (out: NoteOutput, state: OutputState, target: TunedChannel, bend: number): void => {
  if (state.scheme === "mpe" && !state.zoneDeclared) {
    // Registered parameter 6 on the first channel makes the other fifteen one instrument.
    setParameter(out, MPE_MASTER_CHANNEL, 6, MPE_CHANNELS.length);
    state.zoneDeclared = true;
  }
  if (target.bend == null) {
    // Registered parameter 0 is the bend range.
    setParameter(out, target.channel, 0, BEND_RANGE_SEMITONES[state.scheme]);
  }
  if (target.bend !== bend) {
    out.pitchBend(target.channel, BEND_CENTRE + bend);
    target.bend = bend;
  }
};

const usableChannels = (state: OutputState): TunedChannel[] =>
  state.channels.filter((candidate) => !candidate.ordinary);

const longestSilent = (candidates: TunedChannel[]): TunedChannel | null => {
  const silent = candidates.filter((candidate) => candidate.sounding === 0);
  if (silent.length === 0) {
    return null;
  }
  return silent.reduce((best, candidate) => (candidate.lastUsed < best.lastUsed ? candidate : best));
};

/** Standard: the channel for a bend. The note number does not change. */
const chooseBendChannel = (state: OutputState, bend: number): TunedChannel | null => {
  const usable = usableChannels(state);
  if (usable.length === 0) {
    return null;
  }
  const sameBend = usable.find((candidate) => candidate.bend === bend);
  if (sameBend) {
    return sameBend;
  }
  return (
    longestSilent(usable) ??
    usable.reduce((best, candidate) =>
      Math.abs((candidate.bend ?? 0) - bend) < Math.abs((best.bend ?? 0) - bend) ? candidate : best
    )
  );
};

/**
 * MPE: a channel of its own for the note, or, when all are sounding, the channel and the note
 * number on it that come closest to the pitch.
 */
const chooseMpeChannel = (
  state: OutputState,
  pitch: number,
  note: number
): { target: TunedChannel; note: number } | null => {
  const usable = usableChannels(state);
  if (usable.length === 0) {
    return null;
  }
  const silent = longestSilent(usable);
  if (silent) {
    return { target: silent, note };
  }
  const fitted = usable.map((target) => {
    const offset = mpeBendSemitones(target.bend ?? 0);
    const onIt = Math.max(0, Math.min(127, Math.round(pitch - offset)));
    return { target, note: onIt, miss: Math.abs(pitch - onIt - offset) };
  });
  return fitted.reduce((best, candidate) => (candidate.miss < best.miss ? candidate : best));
};

/** An ordinary note on a channel means that channel must stay unbent. */
const keepOrdinary = (out: NoteOutput, state: OutputState, channel: number): void => {
  const taken = state.channels.find((candidate) => candidate.channel === channel);
  if (!taken || taken.ordinary) {
    return;
  }
  taken.ordinary = true;
  if (taken.bend != null && taken.bend !== 0) {
    out.pitchBend(channel, BEND_CENTRE);
    taken.bend = 0;
  }
};

/** How an output is sent tuned notes now. */
export const tuningOf = (out: NoteOutput): TuningScheme => stateOf(out).scheme;

/**
 * Change how an output is sent tuned notes. Notes sounding through this module are stopped
 * and every bent channel is centred, because the two schemes use the channels differently.
 */
export const setTuning = (out: NoteOutput, scheme: TuningScheme): void => {
  const state = stateOf(out);
  if (state.scheme === scheme) {
    return;
  }
  state.voices.forEach((voice) => out.noteOff(voice.tuned.channel, voice.note));
  state.voices.clear();
  state.channels.forEach((used) => {
    if (used.bend != null && used.bend !== 0) {
      out.pitchBend(used.channel, BEND_CENTRE);
    }
  });
  if (state.zoneDeclared) {
    // No member channels: the output is an ordinary sixteen-channel receiver again.
    setParameter(out, MPE_MASTER_CHANNEL, 6, 0);
    state.zoneDeclared = false;
  }
  state.scheme = scheme;
  state.channels = freshChannels(scheme);
};

/** Start a pitch. `channel` is where it goes when it is sent as an ordinary note. */
export const tunedNoteOn = (
  out: NoteOutput,
  channel: number,
  pitch: number,
  velocity: number
): void => {
  const state = stateOf(out);
  const kept = keepOnKeyboard(pitch);
  const key = voiceKey(channel, kept);
  const existing = state.voices.get(key);
  if (existing) {
    existing.count += 1;
    out.noteOn(existing.tuned.channel, existing.note, velocity);
    return;
  }
  const mpe = state.scheme === "mpe";
  const { note, bend } = mpe ? splitPitchMpe(kept) : splitPitch(kept);
  // In MPE the first channel speaks for the whole instrument, so its notes move to the others.
  const ordinary = bend === 0 && !(mpe && channel === MPE_MASTER_CHANNEL);
  if (ordinary) {
    keepOrdinary(out, state, channel);
    out.noteOn(channel, note, velocity);
    return;
  }
  const bendChannel = mpe ? null : chooseBendChannel(state, bend);
  const chosen = mpe
    ? chooseMpeChannel(state, kept, note)
    : bendChannel && { target: bendChannel, note };
  if (!chosen) {
    // No channel can be bent: sound the nearest note rather than nothing.
    out.noteOn(channel, Math.round(kept), velocity);
    return;
  }
  if (chosen.target.sounding === 0) {
    setBend(out, state, chosen.target, bend);
  }
  chosen.target.sounding += 1;
  state.clock += 1;
  chosen.target.lastUsed = state.clock;
  state.voices.set(key, { tuned: chosen.target, note: chosen.note, count: 1 });
  out.noteOn(chosen.target.channel, chosen.note, velocity);
};

/** Stop a pitch started with the same channel and pitch. */
export const tunedNoteOff = (out: NoteOutput, channel: number, pitch: number): void => {
  const state = stateOf(out);
  const kept = keepOnKeyboard(pitch);
  const key = voiceKey(channel, kept);
  const voice = state.voices.get(key);
  if (!voice) {
    // An ordinary note, or one started when no channel could be bent. Both went out as the
    // nearest note on the channel asked for.
    out.noteOff(channel, Math.round(kept));
    return;
  }
  out.noteOff(voice.tuned.channel, voice.note);
  voice.count -= 1;
  if (voice.count > 0) {
    return;
  }
  state.voices.delete(key);
  voice.tuned.sounding = Math.max(0, voice.tuned.sounding - 1);
  state.clock += 1;
  voice.tuned.lastUsed = state.clock;
};
