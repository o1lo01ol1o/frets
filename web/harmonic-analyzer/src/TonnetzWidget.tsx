import * as d3 from "d3";
import { useCallback, useEffect, useMemo, useRef, useState } from "react";
import JZZ, { type MidiOpenResult, type MidiOut } from "jzz";
import PianoRollView from "./PianoRollView";
import { openWebAudioMidiOut } from "./midiSynth";
import {
  keyOf,
  rememberKeys,
  setTuning,
  tunedNoteOff,
  tunedNoteOn,
  type TuningScheme
} from "./tunedVoices";

type TonnetzIntervalOption = {
  id: string;
  label: string;
  steps: number[];
};

type TonnetzStructureOptions = {
  id: string;
  label: string;
  intervals: TonnetzIntervalOption[];
};

type TonnetzTilingOption = {
  id: string;
  label: string;
  /** The ids of the structures that can be put on the tiling; all of them when absent. */
  structures?: string[];
  /** Whether the tiling can be read at other scales. */
  levels?: boolean;
};

type TonnetzLevelOption = {
  value: number;
  label: string;
};

type TonnetzOptionsResponse = {
  structures: TonnetzStructureOptions[];
  tilings?: TonnetzTilingOption[];
  levels?: TonnetzLevelOption[];
};

type TonnetzTilingRequest = {
  structure: string;
  interval: number[];
  degree: string;
  baseMidi?: number;
  tiling?: string;
  level?: number;
};

type TonnetzVertexResponse = {
  coordinate: number[];
  midi: number;
  /** Cents the pitch lies above `midi`; zero outside pure tuning. */
  cents?: number;
  /** The pitch as a MIDI note number with a fraction. */
  pitch?: number;
  /** In pure tuning, the ratio of the pitch to the base note. */
  ratio?: string | null;
  /** The note equal temperament gives the corner; `midi` outside pure tuning. */
  tempered?: number;
  pitchClass: number;
  pitchClassName: string;
  noteName: string;
  octave: number;
  /**
   * What follows the note's letter in the corner's name: "m" at a minor triad, the kind of
   * chord at a seventh chord.
   */
  suffix?: string;
  /** What pressing the corner sounds, where corners are keys. */
  key?: TonnetzPolygonResponse | null;
};

type TonnetzPolygonResponse = {
  faceVertices: [number, number][];
  vertexCoordinates: number[][];
  pitchClasses: number[];
  midiNotes: number[];
  cents?: number[];
  /** The corners' pitches as MIDI note numbers with fractions. */
  pitches?: number[];
  /** The notes equal temperament gives the corners. */
  tempered?: number[];
  /**
   * Whether the notes above are the tile's own (the notes the chords at its corners share)
   * and not one for each corner.
   */
  ownNotes?: boolean;
  chord?: {
    name: string;
    aliases: string[];
  } | null;
};

type TonnetzTilingResponse = {
  structure: string;
  interval: number[];
  degree: string;
  baseMidi: number;
  vertices: TonnetzVertexResponse[];
  polygons: TonnetzPolygonResponse[];
};

type ChordNameInfo = {
  name: string | null;
  aliases: string[];
};

type SequencerPitchSnapshot = {
  baseMidiNotes: number[];
  midiNotes: number[];
  labels: {
    pitchClassNames: string[];
    noteNames: string[];
  };
  chordName: string | null;
  aliases: string[];
  transpose: number;
};

const PITCH_CLASS_NAMES: readonly string[] = [
  "C",
  "Cs",
  "D",
  "Eb",
  "E",
  "F",
  "Fs",
  "G",
  "Gs",
  "A",
  "Bb",
  "B"
] as const;

// A pitch may have a fraction (pure tuning); it is named after its nearest note.
const normalisePitchClass = (value: number): number => ((Math.round(value) % 12) + 12) % 12;

const pitchClassNameFromNumber = (value: number): string => PITCH_CLASS_NAMES[normalisePitchClass(value)];

const midiToNoteName = (midi: number): string => {
  const pc = normalisePitchClass(midi);
  const octave = Math.floor(Math.round(midi) / 12) - 1;
  return `${pitchClassNameFromNumber(pc)}${octave}`;
};

// Keeps a pitch on the MIDI keyboard. The fraction of a pitch is its tuning and is kept;
// `tunedNoteOn` turns it into a bend when the note is sent.
const clampMidi = (note: number): number =>
  Math.max(0, Math.min(127, Math.round(note * 100000) / 100000));
const nearestMidi = (note: number): number => Math.round(clampMidi(note));
const clampVelocity = (value: number): number => Math.max(0, Math.min(127, Math.round(value)));

/**
 * The letter equal temperament gives a corner, when it is not the letter of the note the
 * corner sounds nearest to. Far from the start of a pure tiling the two drift apart.
 */
const temperedLetter = (
  vertex: { midi: number; tempered?: number },
  transpose: number
): string | null =>
  vertex.tempered == null ||
  normalisePitchClass(vertex.tempered) === normalisePitchClass(vertex.midi)
    ? null
    : pitchClassNameFromNumber(vertex.tempered + transpose);

/** How far a pure pitch lies from its note, as text; nothing for an untuned note. */
const formatCents = (cents: number | undefined): string => {
  if (cents == null || Math.abs(cents) < 0.05) {
    return "";
  }
  return ` ${cents > 0 ? "+" : "\u2212"}${Math.abs(cents).toFixed(1)}\u00a2`;
};

const dedupeOrdered = <T,>(values: readonly T[]): T[] => {
  const seen = new Set<T>();
  const result: T[] = [];
  values.forEach((value) => {
    if (!seen.has(value)) {
      seen.add(value);
      result.push(value);
    }
  });
  return result;
};

export type RecordedChord = {
  id: string;
  baseMidiNotes: number[];
  midiNotes: number[];
  pitchClassNames: string[];
  noteNames: string[];
  chordName?: string | null;
  aliases: string[];
  transpose: number;
};

type RecordingEvent =
  | { type: "start"; at: number }
  | { type: "stop"; at: number }
  | { type: "chord-on"; at: number; id: string; notes: number[] }
  | { type: "chord-off"; at: number; id: string };

type PlaybackQuantizationOption = "quarter" | "eighth" | "sixteenth" | "triplet" | "sextuplet";

type PlaybackOptionsPayload = {
  quantization?: PlaybackQuantizationOption;
  loopMeter?: {
    beats: number;
    beatUnit: number;
  };
  tempoBpm?: number;
  trimWindow?: {
    startSeconds: number;
    endSeconds: number;
  };
};

type RenderedChordEvent = {
  id: string;
  onsetSeconds: number;
  durationSeconds: number;
  midiNotes: number[];
  /** The notes' pitches as MIDI note numbers with fractions. */
  pitches?: number[];
  /** The notes equal temperament gives the pitches. */
  keys?: number[];
};

type TrimWindow = {
  startSeconds: number;
  endSeconds: number;
};

type RenderedPlaybackWindow = {
  startSeconds: number;
  endSeconds: number;
};

type RenderedBeatGrid = {
  tempoBpm: number;
  meterBeats: number;
  meterBeatUnit: number;
  startOffsetSeconds: number;
  measureStarts: number[];
  beatStarts: number[];
  subdivisionStarts: number[];
  subdivisionsPerBeat: number | null;
};

type PianoRollGridMode = "seconds" | "beat-subdivision";

export type RenderedPlaybackResponse = {
  midiBase64: string;
  /** The same recording written for an MPE receiver. */
  midiMpeBase64?: string;
  totalSeconds: number;
  sourceTotalSeconds: number;
  window: RenderedPlaybackWindow | null;
  beatGrid: RenderedBeatGrid | null;
  events: RenderedChordEvent[];
};

type SequencerDimension = "a" | "b" | "c" | "d";

type DurationSpec =
  | string
  | {
      numerator: number;
      denominator: number;
    };

type SequencerOperation = "toggle" | "union" | "difference" | "intersection";

type SequencerMidiRoute = {
  enabled: boolean;
  note: number;
  channel: number;
  velocity: number;
  gate: DurationSpec;
};

type TonnetzSequencerState = {
  enabled: boolean;
  selectedVertices: number[][];
  labelVertices?: number[][];
  coordinateMinima?: number[];
  coordinateMaxima?: number[];
  durations: Record<SequencerDimension, DurationSpec>;
  gates?: Record<SequencerDimension, DurationSpec>;
  pitchRoute: SequencerDimension[][];
  midiRoutes: Record<SequencerDimension, SequencerMidiRoute>;
};

type SequencerOnset = {
  beat: number;
  vertices: number[][];
};

type SequencerOnsetSet = {
  dimension: SequencerDimension;
  durationBeats: number;
  onsets: SequencerOnset[];
};

type SequencerMidiEvent = {
  dimension: SequencerDimension;
  onsetBeats: number;
  durationBeats: number;
  note: number;
  channel: number;
  velocity: number;
};

type SequencerPitchGateEvent = {
  onsetBeats: number;
  pitchSlots: number[];
  pitchGateDurations?: Array<{ pitchSlot: number; durationBeats: number }>;
  vertices: number[][];
};

type SequencerVertexOnsets = {
  coordinate: number[];
  beats: number[];
};

type TonnetzSequencerResponse = {
  state: TonnetzSequencerState;
  onsetSets: SequencerOnsetSet[];
  vertexOnsets: SequencerVertexOnsets[];
  pitchGateEvents: SequencerPitchGateEvent[];
  pitchGateOnsets: number[];
  midiEvents: SequencerMidiEvent[];
  totalBeats: number;
  activeVertices: number[][];
};

const DEGREE_OPTIONS = ["I", "II", "III", "IV", "V", "VI", "VII"] as const;
const SVG_SIZE = 720;
const SVG_PADDING = 48;
const MIDI_CHANNEL = 0;

const QUANTIZATION_OPTIONS: Array<{ value: PlaybackQuantizationOption | "none"; label: string }> = [
  { value: "none", label: "No quantization" },
  { value: "quarter", label: "1/4 notes" },
  { value: "eighth", label: "1/8 notes" },
  { value: "sixteenth", label: "1/16 notes" },
  { value: "triplet", label: "Triplets" },
  { value: "sextuplet", label: "Sextuplets" }
] as const;

const SEQUENCER_DIMENSIONS: readonly SequencerDimension[] = ["a", "b", "c", "d"] as const;

const SEQUENCER_DURATION_OPTIONS: Array<{ value: string; label: string }> = [
  { value: "whole", label: "Whole" },
  { value: "dotted-half", label: "Dotted half" },
  { value: "half", label: "Half" },
  { value: "dotted-quarter", label: "Dotted quarter" },
  { value: "quarter", label: "Quarter" },
  { value: "dotted-eighth", label: "Dotted eighth" },
  { value: "eighth", label: "Eighth" },
  { value: "dotted-sixteenth", label: "Dotted sixteenth" },
  { value: "sixteenth", label: "Sixteenth" },
  { value: "triplet", label: "Triplet" },
  { value: "sextuplet", label: "Sextuplet" },
  { value: "dotted-sextuplet", label: "Dotted sextuplet" }
] as const;

const SEQUENCER_OPERATION_OPTIONS: Array<{ value: SequencerOperation; label: string }> = [
  { value: "toggle", label: "Toggle" },
  { value: "union", label: "Union" },
  { value: "difference", label: "Difference" },
  { value: "intersection", label: "Intersection" }
] as const;

const createDefaultSequencerState = (): TonnetzSequencerState => ({
  enabled: false,
  selectedVertices: [],
  durations: {
    a: "quarter",
    b: "quarter",
    c: "quarter",
    d: "quarter"
  },
  gates: {
    a: "sixteenth",
    b: "sixteenth",
    c: "sixteenth",
    d: "sixteenth"
  },
  pitchRoute: [["a"], ["b"], ["c"], ["d"]],
  midiRoutes: {
    a: { enabled: false, note: 60, channel: 0, velocity: 100, gate: { numerator: 1, denominator: 16 } },
    b: { enabled: false, note: 61, channel: 0, velocity: 100, gate: { numerator: 1, denominator: 16 } },
    c: { enabled: false, note: 62, channel: 0, velocity: 100, gate: { numerator: 1, denominator: 16 } },
    d: { enabled: false, note: 63, channel: 0, velocity: 100, gate: { numerator: 1, denominator: 16 } }
  }
});

const createDefaultSequencerGates = (): Record<SequencerDimension, DurationSpec> => ({
  a: "sixteenth",
  b: "sixteenth",
  c: "sixteenth",
  d: "sixteenth"
});

const DEFAULT_TEMPO_BPM = 120;
const TRIM_EPSILON = 1e-4;

const KEYBOARD_NOTE_CODES: readonly string[] = [
  "KeyA",
  "KeyS",
  "KeyD",
  "KeyF",
  "KeyG",
  "KeyH",
  "KeyJ",
  "KeyK",
  "KeyL",
  "Semicolon"
] as const;

const resolveDefaultStructure = (
  structures: TonnetzStructureOptions[]
): TonnetzStructureOptions | null => {
  if (structures.length === 0) {
    return null;
  }
  const byLabel = structures.find((structure) => /tetrad/i.test(structure.label));
  if (byLabel) {
    return byLabel;
  }
  const byId = structures.find((structure) => /tetrad/i.test(structure.id));
  if (byId) {
    return byId;
  }
  return structures[0] ?? null;
};

const coordinateKey = (coord: number[]): string => coord.join(",");

const equalMidiSets = (a: number[] | null, b: number[]): boolean => {
  if (!a || a.length !== b.length) {
    return false;
  }
  return a.every((value, index) => value === b[index]);
};

const equalNumberArrays = (a: number[] | undefined, b: number[]): boolean =>
  Array.isArray(a) && a.length === b.length && a.every((value, index) => value === b[index]);

const formatSequencerBeat = (beat: number): string => {
  if (!Number.isFinite(beat)) {
    return "";
  }
  return beat.toFixed(2);
};


type TonnetzWidgetProps = {
  serverUrl: string;
  onRecordedStack?: (payload: {
    chords: RecordedChord[];
    progression: number[][];
    baseProgression: number[][];
  }) => void;
  onRecordingStateChange?: (isRecording: boolean) => void;
  onLoopEvent?: (payload: { index: number; active: boolean }) => void;
};

type VertexRenderDatum = {
  vertex: TonnetzVertexResponse;
  position: [number, number];
};

type SynthStatus = "idle" | "initializing" | "ready" | "error";

/** The pointer over a key: it cannot be pressed when the synth failed. */
const keyCursor = (status: SynthStatus): string =>
  status === "error" ? "not-allowed" : "pointer";

const AUTO_MIXER_SELECTION = "__auto__";
const NO_MIXER_SELECTION = "__none__";

const parseMeterValue = (beatsInput: string, unitInput: string): { beats: number; beatUnit: number } | undefined => {
  const beats = Number.parseInt(beatsInput, 10);
  const beatUnit = Number.parseInt(unitInput, 10);
  if (Number.isNaN(beats) || Number.isNaN(beatUnit) || beats <= 0 || beatUnit <= 0) {
    return undefined;
  }
  return { beats, beatUnit };
};

export function TonnetzWidget({
  serverUrl,
  onRecordedStack,
  onRecordingStateChange,
  onLoopEvent
}: TonnetzWidgetProps) {
  const containerRef = useRef<HTMLDivElement | null>(null);
  const sequencerContainerRef = useRef<HTMLDivElement | null>(null);
  const svgRef = useRef<SVGSVGElement | null>(null);
  const optionsAbortRef = useRef<AbortController | null>(null);
  const tilingAbortRef = useRef<AbortController | null>(null);
  const midiOutRef = useRef<MidiOut | null>(null);
  const midiMixerOutRef = useRef<MidiOut | null>(null);
  const activeMidiRef = useRef<number[] | null>(null);
  const midiOpenPromiseRef = useRef<Promise<MidiOut | null> | null>(null);
  const midiMixerOpenPromiseRef = useRef<Promise<MidiOut | null> | null>(null);
  const selectedMixerOutputRef = useRef<string>(AUTO_MIXER_SELECTION);
  const synthEnabledRef = useRef(true);
  const chordNameCacheRef = useRef<Map<string, ChordNameInfo>>(new Map());
  const recordedChordsRef = useRef<RecordedChord[]>([]);
  const recordingStartRef = useRef<number | null>(null);
  const recordingEventsRef = useRef<RecordingEvent[]>([]);
  const isRecordingRef = useRef(false);
  const activeChordRecordingRef = useRef<{ id: string; startedAt: number; notes: number[] } | null>(null);
  const lastRecordingRef = useRef<RecordingEvent[] | null>(null);
  const loopTimeoutsRef = useRef<number[]>([]);
  const isLoopingRef = useRef(false);
  const playbackAbortRef = useRef<AbortController | null>(null);
  const loopActiveNotesRef = useRef<Set<number>>(new Set());
  const previousPlaybackOptionsRef = useRef<{
    quantization: PlaybackQuantizationOption | "none";
    meterBeats: string;
    meterUnit: string;
    tempo: number;
    trimStart: number | null;
    trimEnd: number | null;
  }>({
    quantization: "none",
    meterBeats: "4",
    meterUnit: "4",
    tempo: DEFAULT_TEMPO_BPM,
    trimStart: null,
    trimEnd: null
  });
  const activePolygonRef = useRef<TonnetzPolygonResponse | null>(null);
  const pointerActiveRef = useRef(false);
  const keyboardTriggerEnabledRef = useRef(false);
  const pressedKeyboardNotesRef = useRef<Map<string, number>>(new Map());
  const activeChordNotesRef = useRef<number[]>([]);
  const sequencerPitchNotesRef = useRef<number[]>([]);
  const sequencerPitchSnapshotRef = useRef<SequencerPitchSnapshot | null>(null);
  const sequencerStateRef = useRef<TonnetzSequencerState>(createDefaultSequencerState());
  const sequencerResponseRef = useRef<TonnetzSequencerResponse | null>(null);
  const sequencerTimeoutsRef = useRef<number[]>([]);
  const sequencerActiveNotesRef = useRef<Array<{ note: number; channel: number }>>([]);
  const isSequencerPlayingRef = useRef(false);
  const sequencerIterationStartRef = useRef<number | null>(null);
  const sequencerAnimationFrameRef = useRef<number | null>(null);
  const sequencerActiveVertexKeysRef = useRef<Set<string>>(new Set());
  const selectedSequencerVertexKeysRef = useRef<Set<string>>(new Set());
  const sequencerVertexOnsetLabelsRef = useRef<Map<string, string>>(new Map());
  const sequencerRepaintRef = useRef<(() => void) | null>(null);

  const [options, setOptions] = useState<TonnetzStructureOptions[]>([]);
  const [structureId, setStructureId] = useState<string | null>(null);
  const [intervalId, setIntervalId] = useState<string | null>(null);
  const [tilingOptions, setTilingOptions] = useState<TonnetzTilingOption[]>([]);
  const [tilingId, setTilingId] = useState<string | null>(null);
  const [levelOptions, setLevelOptions] = useState<TonnetzLevelOption[]>([]);
  const [level, setLevel] = useState(0);
  const [degree, setDegree] = useState<string>("I");
  const activeTiling = tilingOptions.find((candidate) => candidate.id === tilingId) ?? null;
  // The server says what can be put on each tiling.
  const structureOptions = useMemo(() => {
    const allowed = activeTiling?.structures;
    return allowed ? options.filter((structure) => allowed.includes(structure.id)) : options;
  }, [options, activeTiling]);
  const tilingHasLevels = activeTiling?.levels !== false;
  const [transposeSemitones, setTransposeSemitones] = useState(0);
  const [activeControlTab, setActiveControlTab] = useState<"structure" | "midi" | "render" | "sequencer">("structure");
  const [tiling, setTiling] = useState<TonnetzTilingResponse | null>(null);
  const [loadingOptions, setLoadingOptions] = useState(false);
  const [loadingTiling, setLoadingTiling] = useState(false);
  const [optionsError, setOptionsError] = useState<string | null>(null);
  const [tilingError, setTilingError] = useState<string | null>(null);
  const [synthStatus, setSynthStatus] = useState<SynthStatus>("idle");
  // The picture reads the synth's state through this, so that the synth becoming ready does
  // not redraw the picture and drop the key being held.
  const synthStatusRef = useRef<SynthStatus>(synthStatus);
  synthStatusRef.current = synthStatus;
  const [synthError, setSynthError] = useState<string | null>(null);
  const [synthEnabled, setSynthEnabled] = useState(true);
  const [synthVolume, setSynthVolume] = useState<number>(110);
  const [keyboardTriggerEnabled, setKeyboardTriggerEnabled] = useState(false);
  const [midiMixerStatus, setMidiMixerStatus] = useState<SynthStatus>("idle");
  const [midiMixerError, setMidiMixerError] = useState<string | null>(null);
  const [availableMixerOutputs, setAvailableMixerOutputs] = useState<string[]>([]);
  const [selectedMixerOutput, setSelectedMixerOutput] = useState<string>(AUTO_MIXER_SELECTION);
  // How tuned notes go to the external output and into the downloaded file. The built-in
  // synth always takes Standard: it follows a wide bend less exactly.
  const [midiTuning, setMidiTuning] = useState<TuningScheme>("standard");
  const midiTuningRef = useRef<TuningScheme>("standard");
  const [isRecording, setIsRecording] = useState(false);
  const [recordedChords, setRecordedChords] = useState<RecordedChord[]>([]);
  const [quantizationOption, setQuantizationOption] =
    useState<PlaybackQuantizationOption | "none">("none");
  const [meterBeatsInput, setMeterBeatsInput] = useState<string>("4");
  const [meterUnitInput, setMeterUnitInput] = useState<string>("4");
  const [tempoBpm, setTempoBpm] = useState<number>(DEFAULT_TEMPO_BPM);
  const [renderedPlayback, setRenderedPlayback] = useState<RenderedPlaybackResponse | null>(null);
  const [playbackError, setPlaybackError] = useState<string | null>(null);
  const [isRenderingPlayback, setIsRenderingPlayback] = useState(false);
  const [pendingTrimWindow, setPendingTrimWindow] = useState<TrimWindow | null>(null);
  const [activeTrimWindow, setActiveTrimWindow] = useState<TrimWindow | null>(null);
  const [gridOverlayMode, setGridOverlayMode] = useState<PianoRollGridMode>("seconds");
  const [snapToSubdivision, setSnapToSubdivision] = useState(false);
  const [isLooping, setIsLooping] = useState(false);
  const [currentChordDescription, setCurrentChordDescription] = useState<{
    name: string | null;
    aliases: string[];
    pitchClassNames: string[];
    noteNames: string[];
    transpose: number;
  } | null>(null);
  const [activeView, setActiveView] = useState<"tonnetz" | "piano-roll">("tonnetz");
  const [loopProgress, setLoopProgress] = useState(0);
  const [sequencerState, setSequencerState] = useState<TonnetzSequencerState>(() =>
    createDefaultSequencerState()
  );
  const [sequencerResponse, setSequencerResponse] = useState<TonnetzSequencerResponse | null>(null);
  const [sequencerOperation, setSequencerOperation] = useState<SequencerOperation>("toggle");
  const [sequencerError, setSequencerError] = useState<string | null>(null);
  const [isSequencerApplying, setIsSequencerApplying] = useState(false);
  const [isSequencerPlaying, setIsSequencerPlaying] = useState(false);
  const [sequencerProgress, setSequencerProgress] = useState(0);
  const [sequencerActiveVertexKeys, setSequencerActiveVertexKeys] = useState<Set<string>>(
    () => new Set()
  );
  const previousTransposeRef = useRef(transposeSemitones);
  const synthVolumeRef = useRef(synthVolume);

  const hasRecordedSession =
    lastRecordingRef.current != null && lastRecordingRef.current.length > 0;

  useEffect(() => {
    selectedMixerOutputRef.current = selectedMixerOutput;
  }, [selectedMixerOutput]);

  useEffect(() => {
    synthEnabledRef.current = synthEnabled;
  }, [synthEnabled]);

  useEffect(() => {
    keyboardTriggerEnabledRef.current = keyboardTriggerEnabled;
  }, [keyboardTriggerEnabled]);

  useEffect(() => {
    synthVolumeRef.current = synthVolume;
  }, [synthVolume]);

  const loopIterationStartRef = useRef<number | null>(null);
  const loopAnimationFrameRef = useRef<number | null>(null);
  const renderedPlaybackRef = useRef<RenderedPlaybackResponse | null>(null);
  const activeLoopEventRef = useRef<number | null>(null);

  useEffect(() => {
    renderedPlaybackRef.current = renderedPlayback ?? null;
    if (!renderedPlayback) {
      setLoopProgress(0);
    }
  }, [renderedPlayback]);

  useEffect(() => {
    sequencerStateRef.current = sequencerState;
  }, [sequencerState]);

  useEffect(() => {
    sequencerResponseRef.current = sequencerResponse;
    if (!sequencerResponse) {
      setSequencerProgress(0);
      setSequencerActiveVertexKeys(new Set());
    }
  }, [sequencerResponse]);

  const pianoRollEvents = useMemo(
    () => (renderedPlayback?.events ?? []).map((event) => ({
      ...event,
      midiNotes: event.midiNotes.map(clampMidi)
    })),
    [renderedPlayback]
  );
  // The recording as a file, written the way the tuning setting says.
  const midiDownload = useMemo(() => {
    if (!renderedPlayback?.midiBase64) {
      return null;
    }
    const mpe = midiTuning === "mpe" && renderedPlayback.midiMpeBase64 != null;
    return {
      href: `data:audio/midi;base64,${
        mpe ? renderedPlayback.midiMpeBase64 : renderedPlayback.midiBase64
      }`,
      fileName: mpe ? "tonnetz-loop-mpe.mid" : "tonnetz-loop.mid",
      label: mpe ? "Download MIDI (MPE)" : "Download MIDI"
    };
  }, [renderedPlayback, midiTuning]);

  // Tell the note sender which note equal temperament gives each pitch on show. An MPE
  // receiver is sent that note, with the drift as its bend.
  useEffect(() => {
    if (!tiling) {
      return;
    }
    rememberKeys(
      tiling.vertices
        .filter((vertex) => vertex.pitch != null && vertex.tempered != null)
        .map(
          (vertex) =>
            [clampMidi(vertex.pitch! + transposeSemitones), vertex.tempered! + transposeSemitones] as const
        )
    );
  }, [tiling, transposeSemitones]);
  useEffect(() => {
    rememberKeys(
      (renderedPlayback?.events ?? []).flatMap((event) =>
        (event.pitches ?? []).flatMap((pitch, index) => {
          const key = event.keys?.[index];
          return key == null ? [] : [[clampMidi(pitch), key] as const];
        })
      )
    );
  }, [renderedPlayback]);

  // Changing the scheme stops what is sounding on the external output: the two schemes use
  // its channels differently.
  useEffect(() => {
    midiTuningRef.current = midiTuning;
    if (midiMixerOutRef.current) {
      setTuning(midiMixerOutRef.current, midiTuning);
    }
  }, [midiTuning]);

  const totalPlaybackSeconds = renderedPlayback?.totalSeconds ?? 0;
  const hasRenderedPlayback = renderedPlayback != null;
  const synthStatusDescription = synthEnabled
    ? synthStatus === "ready"
      ? "Ready"
      : synthStatus === "initializing"
        ? "Initialising"
        : synthStatus === "error"
          ? `Error${synthError ? ` – ${synthError}` : ""}`
          : "Idle"
    : "Disabled";
  const mixerStatusDescription =
    midiMixerStatus === "ready"
      ? selectedMixerOutput === NO_MIXER_SELECTION
        ? "Disabled"
        : "Ready"
      : midiMixerStatus === "initializing"
        ? "Initialising"
        : midiMixerStatus === "error"
          ? `Error${midiMixerError ? ` – ${midiMixerError}` : ""}`
          : selectedMixerOutput === NO_MIXER_SELECTION
            ? "Disabled"
            : "Idle";

  useEffect(() => {
    if (!hasRenderedPlayback && activeView === "piano-roll") {
      setActiveView("tonnetz");
    }
  }, [hasRenderedPlayback, activeView]);

  useEffect(() => {
    recordedChordsRef.current = recordedChords;
  }, [recordedChords]);

  useEffect(() => {
    onRecordingStateChange?.(isRecording);
    isRecordingRef.current = isRecording;
  }, [isRecording, onRecordingStateChange]);

  const emitRecordedStack = useCallback(
    (chords: RecordedChord[]) => {
      if (!onRecordedStack) {
        return;
      }
      const baseProgression = chords.map((entry) =>
        Array.from(
          new Set(entry.baseMidiNotes.map((value) => normalisePitchClass(value)))
        ).sort((a, b) => a - b)
      );
      const progression = chords.map((entry) =>
        Array.from(
          new Set(entry.midiNotes.map((value) => normalisePitchClass(value)))
        ).sort((a, b) => a - b)
      );
      // Other parts of the app take whole notes: a pure pitch goes as its nearest note.
      const wholeNoteChords = chords.map((entry) => ({
        ...entry,
        baseMidiNotes: entry.baseMidiNotes.map(nearestMidi),
        midiNotes: entry.midiNotes.map(nearestMidi)
      }));
      onRecordedStack({ chords: wholeNoteChords, progression, baseProgression });
    },
    [onRecordedStack]
  );

  useEffect(() => {
    if (!onRecordedStack) {
      return;
    }
    if (isRecording) {
      return;
    }
    if (recordedChords.length === 0) {
      onRecordedStack({ chords: [], progression: [], baseProgression: [] });
      return;
    }
    emitRecordedStack(recordedChords);
  }, [recordedChords, isRecording, onRecordedStack, emitRecordedStack]);

  const stopChord = useCallback(() => {
    const outputs = [midiOutRef.current, midiMixerOutRef.current].filter(
      (candidate): candidate is MidiOut => candidate != null
    );
    const active = activeMidiRef.current;
    if (outputs.length === 0 || !active || active.length === 0) {
      activeMidiRef.current = null;
      return;
    }
    outputs.forEach((out) => {
      active.forEach((note) => {
        try {
          tunedNoteOff(out, MIDI_CHANNEL, clampMidi(note));
        } catch {
          /* ignore */
        }
      });
    });
    activeMidiRef.current = null;
  }, []);

  useEffect(() => {
    if (synthEnabled) {
      if (synthStatus === "error") {
        setSynthStatus("idle");
      }
      setSynthError(null);
      return;
    }
    stopChord();
    if (midiOutRef.current) {
      try {
        midiOutRef.current.close();
      } catch {
        /* ignore */
      }
      midiOutRef.current = null;
    }
    midiOpenPromiseRef.current = null;
    setSynthStatus("idle");
    setSynthError(null);
  }, [synthEnabled, synthStatus, stopChord]);

  const ensureMidiMixerOut = useCallback(async (): Promise<MidiOut | null> => {
    if (selectedMixerOutputRef.current === NO_MIXER_SELECTION) {
      setMidiMixerStatus("idle");
      setMidiMixerError(null);
      return null;
    }
    if (midiMixerOutRef.current) {
      return midiMixerOutRef.current;
    }
    if (midiMixerOpenPromiseRef.current) {
      return midiMixerOpenPromiseRef.current;
    }
    setMidiMixerStatus("initializing");
    setMidiMixerError(null);
    const engine = JZZ();
    const discoveredOutputs: string[] = [];
    const captureOutputs = () => {
      const info =
        typeof (engine as unknown as { info?: () => { outputs?: Array<{ name?: string }> } }).info === "function"
          ? (engine as unknown as { info: () => { outputs?: Array<{ name?: string }> } }).info()
          : { outputs: [] as Array<{ name?: string }> };
      if (info && Array.isArray(info.outputs)) {
        discoveredOutputs.splice(
          0,
          discoveredOutputs.length,
          ...info.outputs
            .map((port) =>
              typeof port?.name === "string" ? port.name : port?.name ? String(port.name) : ""
            )
            .filter((name): name is string => name.length > 0 && name !== "Web Audio")
        );
      }
    };

    captureOutputs();
    setAvailableMixerOutputs([...discoveredOutputs]);

    const promise = new Promise<MidiOut | null>((resolve) => {
      const selection = selectedMixerOutputRef.current;
      const attempts: Array<
        | string
        | RegExp
        | ((ports: Array<{ name: string }>) => Array<{ name: string }>)
        | undefined
      > = [];
      if (selection && selection !== AUTO_MIXER_SELECTION && selection !== NO_MIXER_SELECTION) {
        attempts.push(selection);
      }
      attempts.push(/midi mixer/i, /mixer/i);
      attempts.push((ports: Array<{ name: string }>) =>
        ports.filter((port) => typeof port.name === "string" && port.name !== "Web Audio")
      );
      attempts.push(undefined);

      let idx = 0;
      let lastError: unknown = null;

      const tryNext = () => {
        if (idx >= attempts.length) {
          midiMixerOpenPromiseRef.current = null;
          captureOutputs();
          setAvailableMixerOutputs([...discoveredOutputs]);
          const message =
            typeof lastError === "string"
              ? lastError
              : lastError instanceof Error
                ? lastError.message
                : "Unable to open MIDI output";
          setMidiMixerStatus("error");
          setMidiMixerError(
            discoveredOutputs.length > 0
              ? `${message}. Available outputs: ${discoveredOutputs.join(", ")}`
              : `${message}. No MIDI outputs reported.`
          );
          resolve(null);
          return;
        }

        const arg = attempts[idx++];
        const opener =
          typeof arg === "undefined"
            ? engine.openMidiOut()
            : ((engine.openMidiOut as unknown as (this: unknown, input: unknown) => MidiOpenResult).call(
                engine,
                arg
              ));
        opener
          .or((error) => {
            lastError = error;
            tryNext();
          })
          .and(function (this: MidiOut) {
            midiMixerOutRef.current = this;
            setTuning(this, midiTuningRef.current);
            midiMixerOpenPromiseRef.current = null;
            captureOutputs();
            setAvailableMixerOutputs([...discoveredOutputs]);
            setMidiMixerStatus("ready");
            setMidiMixerError(null);

            const portInfo =
              typeof (this as unknown as { info?: () => { name?: string } }).info === "function"
                ? (this as unknown as { info: () => { name?: string } }).info()
                : null;
            const portName = typeof portInfo?.name === "string" ? portInfo.name : undefined;
            if (
              portName &&
              (selectedMixerOutputRef.current === AUTO_MIXER_SELECTION ||
                selectedMixerOutputRef.current === "" ||
                selectedMixerOutputRef.current == null)
            ) {
              setSelectedMixerOutput(portName);
            }
            resolve(this);
          });
      };

      tryNext();
    });

    midiMixerOpenPromiseRef.current = promise;
    return promise;
  }, []);

  const ensureMidiOut = useCallback(async (): Promise<MidiOut | null> => {
    if (!synthEnabled) {
      return null;
    }
    if (midiOutRef.current) {
      return midiOutRef.current;
    }
    if (midiOpenPromiseRef.current) {
      return midiOpenPromiseRef.current;
    }
    setSynthStatus("initializing");
    setSynthError(null);
    const promise = openWebAudioMidiOut()
      .then((output) => {
        midiOutRef.current = output;
        midiOpenPromiseRef.current = null;
        setSynthStatus("ready");
        return output;
      })
      .catch((reason: unknown) => {
        midiOpenPromiseRef.current = null;
        setSynthStatus("error");
        const message =
          typeof reason === "string"
            ? reason
            : reason instanceof Error
              ? reason.message
              : "Unable to open MIDI output";
        setSynthError(message);
        return null;
      });
    midiOpenPromiseRef.current = promise;
    return promise;
  }, [synthEnabled]);

  useEffect(() => {
    if (selectedMixerOutput === NO_MIXER_SELECTION) {
      if (midiMixerOutRef.current) {
        try {
          midiMixerOutRef.current.close();
        } catch {
          /* ignore */
        }
        midiMixerOutRef.current = null;
      }
      midiMixerOpenPromiseRef.current = null;
      setMidiMixerStatus("idle");
      setMidiMixerError(null);
      return;
    }
    const currentInfo =
      midiMixerOutRef.current && typeof (midiMixerOutRef.current as unknown as { info?: () => { name?: string } }).info === "function"
        ? (midiMixerOutRef.current as unknown as { info: () => { name?: string } }).info()
        : null;
    const currentName = typeof currentInfo?.name === "string" ? currentInfo.name : undefined;
    if (selectedMixerOutput === AUTO_MIXER_SELECTION && midiMixerOutRef.current) {
      setMidiMixerStatus("ready");
      setMidiMixerError(null);
      return;
    }
    if (
      selectedMixerOutput &&
      selectedMixerOutput !== AUTO_MIXER_SELECTION &&
      selectedMixerOutput === currentName
    ) {
      setMidiMixerStatus("ready");
      setMidiMixerError(null);
      return;
    }
    if (midiMixerOutRef.current) {
      try {
        midiMixerOutRef.current.close();
      } catch {
        /* ignore */
      }
      midiMixerOutRef.current = null;
    }
    midiMixerOpenPromiseRef.current = null;
    if (selectedMixerOutput === AUTO_MIXER_SELECTION || (selectedMixerOutput && selectedMixerOutput.length > 0)) {
      void ensureMidiMixerOut();
    }
  }, [selectedMixerOutput, ensureMidiMixerOut]);

  useEffect(() => {
    if (
      selectedMixerOutput &&
      selectedMixerOutput !== AUTO_MIXER_SELECTION &&
      selectedMixerOutput !== NO_MIXER_SELECTION &&
      selectedMixerOutput.length > 0 &&
      availableMixerOutputs.length > 0 &&
      !availableMixerOutputs.includes(selectedMixerOutput)
    ) {
      setSelectedMixerOutput(AUTO_MIXER_SELECTION);
    }
  }, [availableMixerOutputs, selectedMixerOutput]);

  const playChord = useCallback(
    (midiNotes: number[]) => {
      if (midiNotes.length === 0) {
        return;
      }
      const synthOutput = synthEnabled ? midiOutRef.current : null;
      const mixerOutput = midiMixerOutRef.current;
      if (!synthOutput && !mixerOutput) {
        return;
      }
      if (equalMidiSets(activeMidiRef.current, midiNotes)) {
        return;
      }
      stopChord();
      const clampedNotes = midiNotes.map(clampMidi);
      if (synthOutput) {
        clampedNotes.forEach((note) => {
          try {
            tunedNoteOn(synthOutput, MIDI_CHANNEL, note, clampVelocity(synthVolume));
          } catch {
            /* ignore */
          }
        });
      }
      if (mixerOutput) {
        clampedNotes.forEach((note) => {
          try {
            tunedNoteOn(mixerOutput, MIDI_CHANNEL, note, 110);
          } catch {
            /* ignore */
          }
        });
      }
      activeMidiRef.current = clampedNotes;
    },
    [stopChord, synthEnabled, synthVolume]
  );

  const playSingleNote = useCallback(
    (note: number) => {
      const midiNote = clampMidi(note);
      if (synthEnabledRef.current && !midiOutRef.current) {
        void ensureMidiOut().catch(() => {
          /* ignore */
        });
      }
      if (
        selectedMixerOutputRef.current !== NO_MIXER_SELECTION &&
        !midiMixerOutRef.current
      ) {
        void ensureMidiMixerOut().catch(() => {
          /* ignore */
        });
      }
      if (synthEnabledRef.current && midiOutRef.current) {
        try {
          tunedNoteOn(midiOutRef.current, MIDI_CHANNEL,
            midiNote,
            clampVelocity(synthVolumeRef.current)
          );
        } catch {
          /* ignore */
        }
      }
      if (midiMixerOutRef.current) {
        try {
          tunedNoteOn(midiMixerOutRef.current, MIDI_CHANNEL, midiNote, 110);
        } catch {
          /* ignore */
        }
      }
      const existing = new Set(activeMidiRef.current ?? []);
      if (!existing.has(midiNote)) {
        existing.add(midiNote);
        activeMidiRef.current = Array.from(existing).sort((a, b) => a - b);
      }
    },
    [ensureMidiMixerOut, ensureMidiOut]
  );

  const releaseSingleNote = useCallback((note: number) => {
    const midiNote = clampMidi(note);
    if (synthEnabledRef.current && midiOutRef.current) {
      try {
        tunedNoteOff(midiOutRef.current, MIDI_CHANNEL, midiNote);
      } catch {
        /* ignore */
      }
    }
    if (midiMixerOutRef.current) {
      try {
        tunedNoteOff(midiMixerOutRef.current, MIDI_CHANNEL, midiNote);
      } catch {
        /* ignore */
      }
    }
    const existing = new Set(activeMidiRef.current ?? []);
    if (existing.delete(midiNote)) {
      activeMidiRef.current = existing.size > 0 ? Array.from(existing).sort((a, b) => a - b) : null;
    }
  }, []);

  useEffect(() => {
    if (!keyboardTriggerEnabled) {
      pressedKeyboardNotesRef.current.clear();
      if (activeChordNotesRef.current.length === 0) {
        return;
      }
      stopChord();
    }
  }, [keyboardTriggerEnabled, stopChord]);

  const clearLoopTimeouts = useCallback(() => {
    loopTimeoutsRef.current.forEach((identifier) => {
      window.clearTimeout(identifier);
    });
    loopTimeoutsRef.current = [];
  }, []);

  const clearSequencerTimeouts = useCallback(() => {
    sequencerTimeoutsRef.current.forEach((identifier) => {
      window.clearTimeout(identifier);
    });
    sequencerTimeoutsRef.current = [];
  }, []);

  useEffect(() => {
    if (typeof window === "undefined") {
      return;
    }

    const handleKeyDown = (event: KeyboardEvent) => {
	      if (!keyboardTriggerEnabledRef.current) {
	        return;
	      }
	      if (sequencerStateRef.current.enabled) {
	        return;
	      }
	      if (!pointerActiveRef.current) {
	        return;
	      }
      if (event.metaKey || event.ctrlKey || event.altKey) {
        return;
      }

      const notes = activeChordNotesRef.current;
      if (notes.length === 0) {
        return;
      }

      if (event.code === "Space") {
        if (pressedKeyboardNotesRef.current.has("Space")) {
          return;
        }
        event.preventDefault();
        pressedKeyboardNotesRef.current.clear();
        pressedKeyboardNotesRef.current.set("Space", -1);
        playChord(notes);
        return;
      }

      const keyIndex = KEYBOARD_NOTE_CODES.indexOf(event.code);
      if (keyIndex === -1) {
        return;
      }
      if (keyIndex >= notes.length) {
        return;
      }
      if (pressedKeyboardNotesRef.current.has(event.code)) {
        return;
      }
      event.preventDefault();
      const note = notes[keyIndex];
      playSingleNote(note);
      pressedKeyboardNotesRef.current.set(event.code, note);
    };

    const handleKeyUp = (event: KeyboardEvent) => {
      if (!keyboardTriggerEnabledRef.current) {
        return;
      }
      if (event.code === "Space") {
        if (!pressedKeyboardNotesRef.current.has("Space")) {
          return;
        }
        event.preventDefault();
        pressedKeyboardNotesRef.current.delete("Space");
        stopChord();
        return;
      }
      const note = pressedKeyboardNotesRef.current.get(event.code);
      if (note == null) {
        return;
      }
      event.preventDefault();
      pressedKeyboardNotesRef.current.delete(event.code);
      releaseSingleNote(note);
    };

    window.addEventListener("keydown", handleKeyDown);
    window.addEventListener("keyup", handleKeyUp);
    return () => {
      window.removeEventListener("keydown", handleKeyDown);
      window.removeEventListener("keyup", handleKeyUp);
    };
  }, [playChord, playSingleNote, releaseSingleNote, stopChord]);

  const updateLoopProgress = useCallback(() => {
    const playback = renderedPlaybackRef.current;
    if (!playback || !isLoopingRef.current) {
      if (loopAnimationFrameRef.current != null) {
        window.cancelAnimationFrame(loopAnimationFrameRef.current);
        loopAnimationFrameRef.current = null;
      }
      setLoopProgress(0);
      return;
    }
    const total = playback.totalSeconds > 0 ? playback.totalSeconds : 1;
    const iterationStart = loopIterationStartRef.current;
    if (iterationStart == null) {
      loopIterationStartRef.current = performance.now();
      setLoopProgress(0);
    } else {
      const elapsedSeconds = (performance.now() - iterationStart) / 1000;
      const progressValue = Math.min(1, elapsedSeconds / total);
      setLoopProgress(progressValue);
    }
    loopAnimationFrameRef.current = window.requestAnimationFrame(updateLoopProgress);
  }, []);

  const scheduleLoopPlayback = useCallback(
    async (playback: RenderedPlaybackResponse) => {
      const [synthOut, mixerOut] = await Promise.all([ensureMidiOut(), ensureMidiMixerOut()]);
      if (!isLoopingRef.current) {
        return;
      }
      const allowSynth = synthEnabledRef.current;
      const activeSynthOut = allowSynth ? synthOut : null;
      const activeMixerOut = mixerOut ?? null;
      if (!activeSynthOut && !activeMixerOut) {
        setPlaybackError("No MIDI outputs available for loop playback.");
        isLoopingRef.current = false;
        setIsLooping(false);
        return;
      }
      clearLoopTimeouts();
      loopIterationStartRef.current = performance.now();
      setLoopProgress(0);
      if (loopAnimationFrameRef.current == null) {
        loopAnimationFrameRef.current = window.requestAnimationFrame(updateLoopProgress);
      }
      const queueTimeout = (delayMs: number, action: () => void) => {
        const id = window.setTimeout(action, Math.max(0, delayMs));
        loopTimeoutsRef.current.push(id);
      };
      playback.events.forEach((event, eventIndex) => {
        const onsetMs = event.onsetSeconds * 1000;
        const durationMs = event.durationSeconds * 1000;
        const notes = (event.pitches ?? event.midiNotes).map(clampMidi);
        queueTimeout(onsetMs, () => {
          if (!isLoopingRef.current) {
            return;
          }
          activeLoopEventRef.current = eventIndex;
          onLoopEvent?.({ index: eventIndex, active: true });
          notes.forEach((note) => {
            if (synthEnabledRef.current && activeSynthOut) {
              try {
                tunedNoteOn(activeSynthOut, MIDI_CHANNEL, note, clampVelocity(synthVolume));
              } catch {
                /* ignore */
              }
            }
            if (activeMixerOut) {
              try {
                tunedNoteOn(activeMixerOut, MIDI_CHANNEL, note, 110);
              } catch {
                /* ignore */
              }
            }
            loopActiveNotesRef.current.add(note);
          });
        });
        queueTimeout(onsetMs + durationMs, () => {
          notes.forEach((note) => {
            if (synthEnabledRef.current && activeSynthOut) {
              try {
                tunedNoteOff(activeSynthOut, MIDI_CHANNEL, note);
              } catch {
                /* ignore */
              }
            }
            if (activeMixerOut) {
              try {
                tunedNoteOff(activeMixerOut, MIDI_CHANNEL, note);
              } catch {
                /* ignore */
              }
            }
          });
          notes.forEach((note) => {
            loopActiveNotesRef.current.delete(note);
          });
          if (activeLoopEventRef.current === eventIndex) {
            onLoopEvent?.({ index: eventIndex, active: false });
          }
        });
      });
      queueTimeout(Math.max(0, playback.totalSeconds * 1000), () => {
        if (!isLoopingRef.current) {
          return;
        }
        void scheduleLoopPlayback(playback);
      });
    },
    [
      ensureMidiMixerOut,
      ensureMidiOut,
      clearLoopTimeouts,
      setPlaybackError,
      setIsLooping,
      updateLoopProgress,
      setLoopProgress,
      synthVolume
    ]
  );

  const stopLoopPlayback = useCallback(() => {
    isLoopingRef.current = false;
    clearLoopTimeouts();
    setIsLooping(false);
    const outputs = [midiOutRef.current, midiMixerOutRef.current].filter(
      (candidate): candidate is MidiOut => candidate != null
    );
    if (outputs.length > 0 && loopActiveNotesRef.current.size > 0) {
      outputs.forEach((out) => {
        loopActiveNotesRef.current.forEach((note) => {
          try {
            tunedNoteOff(out, MIDI_CHANNEL, note);
          } catch {
            /* ignore */
          }
        });
      });
    }
    loopActiveNotesRef.current.clear();
    stopChord();
    if (loopAnimationFrameRef.current != null) {
      window.cancelAnimationFrame(loopAnimationFrameRef.current);
      loopAnimationFrameRef.current = null;
    }
    loopIterationStartRef.current = null;
    if (activeLoopEventRef.current != null) {
      onLoopEvent?.({ index: activeLoopEventRef.current, active: false });
      activeLoopEventRef.current = null;
    }
    setLoopProgress(0);
  }, [clearLoopTimeouts, setLoopProgress, stopChord]);

  const updateSequencerProgress = useCallback(() => {
    const response = sequencerResponseRef.current;
    if (!response || !isSequencerPlayingRef.current) {
      if (sequencerAnimationFrameRef.current != null) {
        window.cancelAnimationFrame(sequencerAnimationFrameRef.current);
        sequencerAnimationFrameRef.current = null;
      }
      setSequencerProgress(0);
      return;
    }
    const secondsPerBeat = 60 / Math.max(20, Math.min(400, tempoBpm || DEFAULT_TEMPO_BPM));
    const totalSeconds = Math.max(response.totalBeats * secondsPerBeat, 0.001);
    const iterationStart = sequencerIterationStartRef.current;
    if (iterationStart == null) {
      sequencerIterationStartRef.current = performance.now();
      setSequencerProgress(0);
    } else {
      const elapsedSeconds = (performance.now() - iterationStart) / 1000;
      setSequencerProgress(Math.min(1, elapsedSeconds / totalSeconds));
    }
    sequencerAnimationFrameRef.current = window.requestAnimationFrame(updateSequencerProgress);
  }, [tempoBpm]);

  const stopSequencerPlayback = useCallback(() => {
    isSequencerPlayingRef.current = false;
    clearSequencerTimeouts();
    setIsSequencerPlaying(false);
    const outputs = [midiOutRef.current, midiMixerOutRef.current].filter(
      (candidate): candidate is MidiOut => candidate != null
    );
    if (outputs.length > 0 && sequencerActiveNotesRef.current.length > 0) {
      outputs.forEach((out) => {
        sequencerActiveNotesRef.current.forEach(({ note, channel }) => {
          try {
            tunedNoteOff(out, channel, clampMidi(note));
          } catch {
            /* ignore */
          }
        });
      });
    }
    sequencerActiveNotesRef.current = [];
    if (sequencerAnimationFrameRef.current != null) {
      window.cancelAnimationFrame(sequencerAnimationFrameRef.current);
      sequencerAnimationFrameRef.current = null;
    }
    sequencerIterationStartRef.current = null;
    setSequencerProgress(0);
    setSequencerActiveVertexKeys(new Set());
  }, [clearSequencerTimeouts]);

  const currentPitchGateSnapshot = useCallback((): SequencerPitchSnapshot | null => {
    const sequencerPitchNotes = sequencerPitchNotesRef.current.map(clampMidi);
    const activeNotes =
      sequencerStateRef.current.enabled && sequencerPitchNotes.length > 0
        ? sequencerPitchNotes
        : activeMidiRef.current?.map(clampMidi) ?? [];
    if (activeNotes.length === 0) {
      return null;
    }
    const snapshot = sequencerPitchSnapshotRef.current;
    const transpose = snapshot?.transpose ?? transposeSemitones;
    return {
      baseMidiNotes: activeNotes.map((note) => clampMidi(note - transpose)),
      midiNotes: activeNotes,
      labels: {
        pitchClassNames: dedupeOrdered(activeNotes.map((note) => pitchClassNameFromNumber(note))),
        noteNames: dedupeOrdered(activeNotes.map((note) => midiToNoteName(note)))
      },
      chordName: snapshot?.chordName ?? null,
      aliases: snapshot?.aliases ?? [],
      transpose
    };
  }, [transposeSemitones]);

  const recordSequencerPitchGate = useCallback((scheduledAt: number, durationMs: number, snapshot: SequencerPitchSnapshot) => {
    if (!isRecordingRef.current) {
      return;
    }
    const startTime = recordingStartRef.current;
    if (startTime == null || !snapshot || snapshot.midiNotes.length === 0) {
      return;
    }
    const id = `seq-${Date.now()}-${Math.random().toString(36).slice(2, 10)}`;
    const onset = Math.max(0, scheduledAt - startTime);
    const duration = Math.max(10, durationMs);
    const entry: RecordedChord = {
      id,
      baseMidiNotes: snapshot.baseMidiNotes.map(clampMidi),
      midiNotes: snapshot.midiNotes.map(clampMidi),
      pitchClassNames: [...snapshot.labels.pitchClassNames],
      noteNames: [...snapshot.labels.noteNames],
      chordName: snapshot.chordName,
      aliases: [...snapshot.aliases],
      transpose: snapshot.transpose
    };
    setRecordedChords((prev) => [...prev, entry]);
    recordingEventsRef.current.push({
      type: "chord-on",
      at: onset,
      id,
      notes: entry.midiNotes
    });
    recordingEventsRef.current.push({
      type: "chord-off",
      at: onset + duration,
      id
    });
  }, []);

  const selectSequencerPitchSlots = useCallback(
    (snapshot: SequencerPitchSnapshot, pitchSlots: number[]): SequencerPitchSnapshot | null => {
      const slots = Array.from(
        new Set(
          pitchSlots
            .map((slot) => Math.round(slot))
            .filter((slot) => slot >= 0 && slot < snapshot.midiNotes.length)
        )
      ).sort((a, b) => a - b);
      if (slots.length === 0) {
        return null;
      }
      const midiNotes = slots.map((slot) => clampMidi(snapshot.midiNotes[slot]!));
      const baseMidiNotes = slots.map((slot) =>
        clampMidi(snapshot.baseMidiNotes[slot] ?? snapshot.midiNotes[slot]! - snapshot.transpose)
      );
      return {
        baseMidiNotes,
        midiNotes,
        labels: {
          pitchClassNames: dedupeOrdered(midiNotes.map((note) => pitchClassNameFromNumber(note))),
          noteNames: dedupeOrdered(midiNotes.map((note) => midiToNoteName(note)))
        },
        chordName: slots.length === snapshot.midiNotes.length ? snapshot.chordName : null,
        aliases: slots.length === snapshot.midiNotes.length ? [...snapshot.aliases] : [],
        transpose: snapshot.transpose
      };
    },
    []
  );

  const scheduleSequencerPlayback = useCallback(
    async (response: TonnetzSequencerResponse) => {
      const totalBeats = response.totalBeats;
      if (totalBeats <= 0) {
        setSequencerError("Select sequencer vertices before playback.");
        isSequencerPlayingRef.current = false;
        setIsSequencerPlaying(false);
        return;
      }
      let synthOut: MidiOut | null = null;
      let mixerOut: MidiOut | null = null;
      try {
        [synthOut, mixerOut] = await Promise.all([ensureMidiOut(), ensureMidiMixerOut()]);
      } catch {
        setSequencerError("Sequencer is looping without an available MIDI output.");
      }
      if (!isSequencerPlayingRef.current) {
        return;
      }
      const activeSynthOut = synthEnabledRef.current ? synthOut : null;
      const activeMixerOut = mixerOut ?? null;
      if (!activeSynthOut && !activeMixerOut) {
        setSequencerError("Sequencer is looping without an available MIDI output.");
      }
      sequencerIterationStartRef.current = performance.now();
      setSequencerProgress(0);
      const secondsPerBeat = 60 / Math.max(20, Math.min(400, tempoBpm || DEFAULT_TEMPO_BPM));
      const queueTimeout = (delayMs: number, action: () => void) => {
        const id = window.setTimeout(() => {
          sequencerTimeoutsRef.current = sequencerTimeoutsRef.current.filter(
            (identifier) => identifier !== id
          );
          action();
        }, Math.max(0, delayMs));
        sequencerTimeoutsRef.current.push(id);
      };
      // Keep every vertex lit for the full duration of its onset's gate. A
      // reference count lets overlapping onsets (across dimensions) that share a
      // vertex hold it lit until the last one releases, so the highlighted set
      // is the union of everything sounding at the current time.
      const activeVertexCounts = new Map<string, number>();
      const commitActiveVertices = () => {
        const keys = new Set<string>();
        activeVertexCounts.forEach((count, key) => {
          if (count > 0) {
            keys.add(key);
          }
        });
        setSequencerActiveVertexKeys(keys);
      };
      const gateVerticesOn = (vertices: number[][]) => {
        vertices.forEach((coord) => {
          const key = coordinateKey(coord);
          activeVertexCounts.set(key, (activeVertexCounts.get(key) ?? 0) + 1);
        });
        commitActiveVertices();
      };
      const gateVerticesOff = (vertices: number[][]) => {
        vertices.forEach((coord) => {
          const key = coordinateKey(coord);
          const next = (activeVertexCounts.get(key) ?? 0) - 1;
          if (next > 0) {
            activeVertexCounts.set(key, next);
          } else {
            activeVertexCounts.delete(key);
          }
        });
        commitActiveVertices();
      };

      // Highlight the GLOBAL onset pattern: every lattice vertex (from
      // vertexOnsets, computed over all label vertices) lights at the time it
      // *would* trigger if it were selected — selection-independent — so the
      // pattern of the whole tonnetz at the current time is visible. Each light
      // is held for one finest-grid step (the smallest dimension duration) so
      // the sweep tiles without gaps or overlap.
      const dimensionGateBeats = response.onsetSets
        .map((onsetSet) => onsetSet.durationBeats)
        .filter((beats) => beats > 0);
      const gateBeats = dimensionGateBeats.length > 0 ? Math.min(...dimensionGateBeats) : 1;
      const gateMs = Math.max(40, gateBeats * secondsPerBeat * 1000);
      response.vertexOnsets.forEach((vertexOnset) => {
        const coords = [vertexOnset.coordinate];
        vertexOnset.beats.forEach((beat) => {
          const onsetMs = beat * secondsPerBeat * 1000;
          queueTimeout(onsetMs, () => {
            if (!isSequencerPlayingRef.current) {
              return;
            }
            gateVerticesOn(coords);
          });
          queueTimeout(onsetMs + gateMs, () => {
            if (!isSequencerPlayingRef.current) {
              return;
            }
            gateVerticesOff(coords);
          });
        });
      });

      response.midiEvents.forEach((event) => {
        const note = clampMidi(event.note);
        const channel = Math.max(0, Math.min(15, Math.round(event.channel)));
        const velocity = clampVelocity(event.velocity);
        const onsetMs = event.onsetBeats * secondsPerBeat * 1000;
        const durationMs = Math.max(10, event.durationBeats * secondsPerBeat * 1000);
        queueTimeout(onsetMs, () => {
          if (!isSequencerPlayingRef.current) {
            return;
          }
          if (activeSynthOut && synthEnabledRef.current) {
            try {
              tunedNoteOn(activeSynthOut, channel, note, velocity);
            } catch {
              /* ignore */
            }
          }
          if (activeMixerOut) {
            try {
              tunedNoteOn(activeMixerOut, channel, note, velocity);
            } catch {
              /* ignore */
            }
          }
          sequencerActiveNotesRef.current.push({ note, channel });
        });
        queueTimeout(onsetMs + durationMs, () => {
          if (activeSynthOut && synthEnabledRef.current) {
            try {
              tunedNoteOff(activeSynthOut, channel, note);
            } catch {
              /* ignore */
            }
          }
          if (activeMixerOut) {
            try {
              tunedNoteOff(activeMixerOut, channel, note);
            } catch {
              /* ignore */
            }
          }
          sequencerActiveNotesRef.current = sequencerActiveNotesRef.current.filter(
            (entry) => entry.note !== note || entry.channel !== channel
          );
        });
      });

      const pitchGateMs = Math.max(20, secondsPerBeat / 16 * 1000);
      const responsePitchGateEvents = response.pitchGateEvents ?? [];
      const pitchGateEvents =
        responsePitchGateEvents.length > 0
          ? responsePitchGateEvents
          : response.pitchGateOnsets.map((beat) => ({
              onsetBeats: beat,
              pitchSlots: [0, 1, 2, 3],
              pitchGateDurations: [],
              vertices: []
            }));
      pitchGateEvents.forEach((event) => {
        const onsetMs = event.onsetBeats * secondsPerBeat * 1000;
        const scheduledAt = (sequencerIterationStartRef.current ?? performance.now()) + onsetMs;
        let triggeredPitchNotes: Array<{ note: number; durationMs: number }> = [];
        queueTimeout(onsetMs, () => {
          if (!isSequencerPlayingRef.current) {
            return;
          }
          const pitchSnapshot = currentPitchGateSnapshot();
          const routedSnapshot = pitchSnapshot
            ? selectSequencerPitchSlots(pitchSnapshot, event.pitchSlots)
            : null;
          const pitchNotes = routedSnapshot?.midiNotes.map(clampMidi) ?? [];
          if (!routedSnapshot || pitchNotes.length === 0) {
            return;
          }
          const durationBySlot = new Map(
            (event.pitchGateDurations ?? []).map((entry) => [
              Math.round(entry.pitchSlot),
              Math.max(10, entry.durationBeats * secondsPerBeat * 1000)
            ])
          );
          const slots = Array.from(
            new Set(
              event.pitchSlots
                .map((slot) => Math.round(slot))
                .filter((slot) => slot >= 0)
            )
          ).sort((a, b) => a - b);
          const longestDurationMs = Math.max(
            pitchGateMs,
            ...slots.map((slot) => durationBySlot.get(slot) ?? pitchGateMs)
          );
          triggeredPitchNotes = pitchNotes.map((note, index) => ({
            note,
            durationMs: durationBySlot.get(slots[index] ?? -1) ?? pitchGateMs
          }));
          recordSequencerPitchGate(scheduledAt, longestDurationMs, routedSnapshot);
          triggeredPitchNotes.forEach(({ note, durationMs }) => {
            if (activeSynthOut && synthEnabledRef.current) {
              try {
                tunedNoteOn(activeSynthOut, MIDI_CHANNEL, note, clampVelocity(synthVolumeRef.current));
              } catch {
                /* ignore */
              }
            }
            if (activeMixerOut) {
              try {
                tunedNoteOn(activeMixerOut, MIDI_CHANNEL, note, 110);
              } catch {
                /* ignore */
              }
            }
            sequencerActiveNotesRef.current.push({ note, channel: MIDI_CHANNEL });
            queueTimeout(onsetMs + durationMs, () => {
              if (activeSynthOut && synthEnabledRef.current) {
                try {
                  tunedNoteOff(activeSynthOut, MIDI_CHANNEL, note);
                } catch {
                  /* ignore */
                }
              }
              if (activeMixerOut) {
                try {
                  tunedNoteOff(activeMixerOut, MIDI_CHANNEL, note);
                } catch {
                  /* ignore */
                }
              }
              sequencerActiveNotesRef.current = sequencerActiveNotesRef.current.filter(
                (entry) => entry.channel !== MIDI_CHANNEL || entry.note !== note
              );
            });
          });
        });
      });

      queueTimeout(totalBeats * secondsPerBeat * 1000, () => {
        if (!isSequencerPlayingRef.current) {
          return;
        }
        void scheduleSequencerPlayback(sequencerResponseRef.current ?? response);
      });
    },
    [
      currentPitchGateSnapshot,
      ensureMidiMixerOut,
      ensureMidiOut,
      recordSequencerPitchGate,
      selectSequencerPitchSlots,
      tempoBpm
    ]
  );

  const startSequencerPlayback = useCallback(
    (response: TonnetzSequencerResponse) => {
      stopLoopPlayback();
      stopSequencerPlayback();
      setSequencerError(null);
      isSequencerPlayingRef.current = true;
      setIsSequencerPlaying(true);
      sequencerResponseRef.current = response;
      sequencerIterationStartRef.current = performance.now();
      setSequencerProgress(0);
      if (sequencerAnimationFrameRef.current != null) {
        window.cancelAnimationFrame(sequencerAnimationFrameRef.current);
      }
      sequencerAnimationFrameRef.current = window.requestAnimationFrame(updateSequencerProgress);
      void scheduleSequencerPlayback(response);
    },
    [scheduleSequencerPlayback, stopLoopPlayback, stopSequencerPlayback, updateSequencerProgress]
  );

  const startLoopPlayback = useCallback(
    (playback: RenderedPlaybackResponse) => {
      stopLoopPlayback();
      stopSequencerPlayback();
      isLoopingRef.current = true;
      setIsLooping(true);
      setPlaybackError(null);
      renderedPlaybackRef.current = playback;
      loopIterationStartRef.current = performance.now();
      setLoopProgress(0);
      if (loopAnimationFrameRef.current != null) {
        window.cancelAnimationFrame(loopAnimationFrameRef.current);
      }
      loopAnimationFrameRef.current = window.requestAnimationFrame(updateLoopProgress);
      void scheduleLoopPlayback(playback);
    },
    [scheduleLoopPlayback, setLoopProgress, setPlaybackError, stopLoopPlayback, stopSequencerPlayback, updateLoopProgress]
  );

  const handleLoopPlay = useCallback(() => {
    const playback = renderedPlaybackRef.current ?? renderedPlayback;
    if (playback && playback.events.length > 0) {
      startLoopPlayback(playback);
    }
  }, [renderedPlayback, startLoopPlayback]);

  const handleLoopStop = useCallback(() => {
    stopLoopPlayback();
  }, [stopLoopPlayback]);

  const handlePendingTrimWindowChange = useCallback((next: TrimWindow) => {
    setPendingTrimWindow(next);
  }, []);

  const handleApplyTrimWindow = useCallback(() => {
    const playback = renderedPlaybackRef.current ?? renderedPlayback;
    if (!playback) {
      return;
    }
    const total = playback.sourceTotalSeconds;
    const current = pendingTrimWindow ?? {
      startSeconds: 0,
      endSeconds: total
    };
    const safeStart = Math.max(0, Math.min(current.startSeconds, total));
    const safeEnd = Math.max(safeStart, Math.min(current.endSeconds, total));
    const normalizedWindow = {
      startSeconds: Number(safeStart.toFixed(4)),
      endSeconds: Number(safeEnd.toFixed(4))
    };
    setPendingTrimWindow(normalizedWindow);
    const isFullRange =
      normalizedWindow.startSeconds <= TRIM_EPSILON &&
      Math.abs(normalizedWindow.endSeconds - total) <= TRIM_EPSILON;
    if (isFullRange) {
      if (activeTrimWindow != null) {
        setActiveTrimWindow(null);
      }
      return;
    }
    if (
      activeTrimWindow &&
      Math.abs(activeTrimWindow.startSeconds - normalizedWindow.startSeconds) <= TRIM_EPSILON &&
      Math.abs(activeTrimWindow.endSeconds - normalizedWindow.endSeconds) <= TRIM_EPSILON
    ) {
      return;
    }
    setActiveTrimWindow(normalizedWindow);
  }, [activeTrimWindow, pendingTrimWindow, renderedPlayback]);

  const handleResetTrimWindow = useCallback(() => {
    const playback = renderedPlaybackRef.current ?? renderedPlayback;
    if (!playback) {
      setPendingTrimWindow(null);
      setActiveTrimWindow(null);
      return;
    }
    const total = playback.sourceTotalSeconds;
    const resetWindow = { startSeconds: 0, endSeconds: total };
    setPendingTrimWindow(resetWindow);
    setActiveTrimWindow(null);
  }, [renderedPlayback]);

  const handleGridModeChange = useCallback(
    (mode: PianoRollGridMode) => {
      if (mode === "beat-subdivision" && !(renderedPlayback?.beatGrid)) {
        setGridOverlayMode("seconds");
        return;
      }
      setGridOverlayMode(mode);
    },
    [renderedPlayback]
  );

  const handleSnapToSubdivisionChange = useCallback(
    (value: boolean) => {
      if (value && !(renderedPlayback?.beatGrid)) {
        return;
      }
      setSnapToSubdivision(value);
    },
    [renderedPlayback]
  );

  useEffect(() => {
    return () => {
      stopLoopPlayback();
      stopSequencerPlayback();
    };
  }, [stopLoopPlayback, stopSequencerPlayback]);

  const endActiveChord = useCallback((timestamp: number) => {
    const startTime = recordingStartRef.current;
    const active = activeChordRecordingRef.current;
    if (startTime == null || !active) {
      return;
    }
    const relative = Math.max(0, timestamp - startTime);
    recordingEventsRef.current.push({
      type: "chord-off",
      at: relative,
      id: active.id
    });
    activeChordRecordingRef.current = null;
  }, []);

  const resetRecordingState = useCallback(() => {
    recordingStartRef.current = null;
    recordingEventsRef.current = [];
    activeChordRecordingRef.current = null;
  }, []);

  const submitRecording = useCallback(
    async (events: RecordingEvent[]) => {
      const trimmedUrl = serverUrl.trim();
      if (!trimmedUrl) {
        setPlaybackError("Server URL is not configured.");
        return;
      }
      stopLoopPlayback();
      playbackAbortRef.current?.abort();
      const controller = new AbortController();
      playbackAbortRef.current = controller;
      setIsRenderingPlayback(true);
      setPlaybackError(null);
      const normalizedEvents = events.map((event) => {
        const at = Number(event.at.toFixed(3));
        if (event.type === "chord-on") {
          return {
            type: "chord-on",
            at,
            id: event.id,
            // A pure pitch keeps its fraction; the renderer returns it with the event.
            notes: event.notes.map(clampMidi),
            // The note equal temperament gives each pitch, for the MPE form of the file.
            keys: event.notes.map((note) => keyOf(clampMidi(note)))
          };
        }
        if (event.type === "chord-off") {
          return {
            type: "chord-off",
            at,
            id: event.id
          };
        }
        return {
          type: event.type,
          at
        };
      });
      const sanitizedTempoCandidate =
        Number.isFinite(tempoBpm) && tempoBpm > 0 ? tempoBpm : DEFAULT_TEMPO_BPM;
      const sanitizedTempo = Math.min(400, Math.max(20, sanitizedTempoCandidate));
      const optionsPayload: PlaybackOptionsPayload = {
        tempoBpm: sanitizedTempo
      };
      if (quantizationOption !== "none") {
        optionsPayload.quantization = quantizationOption;
      }
      const meterPayload = parseMeterValue(meterBeatsInput, meterUnitInput);
      if (meterPayload) {
        optionsPayload.loopMeter = meterPayload;
      }
      if (activeTrimWindow) {
        const startSeconds = Math.max(0, activeTrimWindow.startSeconds);
        const endCandidate = Math.max(startSeconds + 0.001, activeTrimWindow.endSeconds);
        optionsPayload.trimWindow = {
          startSeconds: Number(startSeconds.toFixed(4)),
          endSeconds: Number(endCandidate.toFixed(4))
        };
      }
      try {
        const response = await fetch(
          `${trimmedUrl.replace(/\/+$/, "")}/tonnetz/recording/render`,
          {
            method: "POST",
            headers: { "Content-Type": "application/json" },
            body: JSON.stringify({
              events: normalizedEvents,
              options: optionsPayload
            }),
            signal: controller.signal
          }
        );
        if (!response.ok) {
          const message = await response.text();
          let errorMessage = message;
          try {
            const parsed = JSON.parse(message) as { error?: string };
            if (parsed && typeof parsed.error === "string") {
              errorMessage = parsed.error;
            }
          } catch {
            /* ignore malformed error bodies */
          }
          throw new Error(
            errorMessage !== "" ? errorMessage : `Playback rendering failed (${response.status})`
          );
        }
        const data = (await response.json()) as RenderedPlaybackResponse;
        const trimmedWindow =
          data.window != null
            ? {
                startSeconds: data.window.startSeconds,
                endSeconds: data.window.endSeconds
              }
            : null;
        setActiveTrimWindow(trimmedWindow);
        setPendingTrimWindow(
          trimmedWindow ?? {
            startSeconds: 0,
            endSeconds: data.sourceTotalSeconds
          }
        );
        if (!data.beatGrid) {
          setGridOverlayMode("seconds");
          setSnapToSubdivision(false);
        }
        setRenderedPlayback(data);
        setPlaybackError(null);
      } catch (error) {
        if (error instanceof DOMException && error.name === "AbortError") {
          return;
        }
        const message =
          error instanceof Error ? error.message : "Failed to render loop playback.";
        setPlaybackError(message);
        setRenderedPlayback(null);
        setActiveTrimWindow(null);
        setPendingTrimWindow(null);
        setGridOverlayMode("seconds");
        setSnapToSubdivision(false);
      } finally {
        setIsRenderingPlayback(false);
        playbackAbortRef.current = null;
      }
    },
    [
      activeTrimWindow,
      meterBeatsInput,
      meterUnitInput,
      quantizationOption,
      serverUrl,
      stopLoopPlayback,
      tempoBpm
    ]
  );

  const startRecordingSession = useCallback(() => {
    stopLoopPlayback();
    resetRecordingState();
    setRenderedPlayback(null);
    setPlaybackError(null);
    setActiveTrimWindow(null);
    setPendingTrimWindow(null);
    setGridOverlayMode("seconds");
    setSnapToSubdivision(false);
    setRecordedChords([]);
    lastRecordingRef.current = null;
    const start = isSequencerPlayingRef.current
      ? sequencerIterationStartRef.current ?? performance.now()
      : performance.now();
    recordingStartRef.current = start;
    recordingEventsRef.current = [
      {
        type: "start",
        at: 0
      }
    ];
    activeChordRecordingRef.current = null;
  }, [resetRecordingState, stopLoopPlayback]);

  const finishRecordingSession = useCallback(() => {
    const startTime = recordingStartRef.current;
    if (startTime == null) {
      return;
    }
    const now = performance.now();
    endActiveChord(now);
    const snapshot = recordingEventsRef.current.slice();
    snapshot.push({
      type: "stop",
      at: Math.max(0, now - startTime)
    });
    resetRecordingState();
    const recordedChordEvents = snapshot.filter((event) => event.type === "chord-on");
    if (recordedChordEvents.length === 0) {
      setPlaybackError("No chords were captured during this recording.");
      setRenderedPlayback(null);
      setActiveTrimWindow(null);
      setPendingTrimWindow(null);
      setGridOverlayMode("seconds");
      setSnapToSubdivision(false);
      return;
    }
    lastRecordingRef.current = snapshot;
    void submitRecording(snapshot);
  }, [endActiveChord, resetRecordingState, submitRecording]);

  useEffect(() => {
    if (typeof window === "undefined") {
      return;
    }
    setSynthStatus("idle");
    setSynthError(null);
    setMidiMixerStatus("idle");
    setMidiMixerError(null);
    try {
      JZZ.synth.Tiny.register("Web Audio");
    } catch {
      /* registration may fail if already registered */
    }
    return () => {
      optionsAbortRef.current?.abort();
      tilingAbortRef.current?.abort();
      stopLoopPlayback();
      stopSequencerPlayback();
      playbackAbortRef.current?.abort();
      playbackAbortRef.current = null;
      stopChord();
      if (midiOutRef.current) {
        try {
          midiOutRef.current.close();
        } catch {
          /* ignore */
        }
        midiOutRef.current = null;
      }
      if (midiMixerOutRef.current) {
        try {
          midiMixerOutRef.current.close();
        } catch {
          /* ignore */
        }
        midiMixerOutRef.current = null;
      }
      midiOpenPromiseRef.current = null;
      setSynthStatus("idle");
      setSynthError(null);
      setMidiMixerStatus("idle");
      setMidiMixerError(null);
      setAvailableMixerOutputs([]);
      midiMixerOpenPromiseRef.current = null;
    };
  }, [stopChord, stopLoopPlayback, stopSequencerPlayback]);

  useEffect(() => {
    chordNameCacheRef.current.clear();
  }, [serverUrl]);

  useEffect(() => {
    stopChord();
    stopLoopPlayback();
    stopSequencerPlayback();
    setCurrentChordDescription(null);

    const previous = previousTransposeRef.current;
    if (transposeSemitones === previous) {
      return;
    }

    const delta = transposeSemitones - previous;
    previousTransposeRef.current = transposeSemitones;

    if (delta === 0) {
      return;
    }

    const hasServerUrl = serverUrl.trim().length > 0;

    setRecordedChords((prev) => {
      if (prev.length === 0) {
        return prev;
      }
      return prev.map((entry) => {
        const newTranspose = entry.transpose + delta;
        const transposedMidi = entry.baseMidiNotes.map((note) => clampMidi(note + newTranspose));
        const pitchClassNames = dedupeOrdered(
          transposedMidi.map((note) => pitchClassNameFromNumber(note))
        );
        const noteNames = dedupeOrdered(transposedMidi.map((note) => midiToNoteName(note)));
        return {
          ...entry,
          midiNotes: transposedMidi,
          pitchClassNames,
          noteNames,
          transpose: newTranspose
        };
      });
    });

    if (recordingEventsRef.current.length > 0) {
      recordingEventsRef.current = recordingEventsRef.current.map((event) =>
        event.type === "chord-on"
          ? { ...event, notes: event.notes.map((note) => clampMidi(note + delta)) }
          : event
      );
    }

    if (lastRecordingRef.current && lastRecordingRef.current.length > 0) {
      const updatedSnapshot = lastRecordingRef.current.map((event) =>
        event.type === "chord-on"
          ? { ...event, notes: event.notes.map((note) => clampMidi(note + delta)) }
          : event
      );
      lastRecordingRef.current = updatedSnapshot;
      if (!isRecording && hasServerUrl) {
        void submitRecording(updatedSnapshot);
      }
    }
  }, [transposeSemitones, stopChord, stopLoopPlayback, stopSequencerPlayback, isRecording, submitRecording, serverUrl]);

  useEffect(() => {
    if (!serverUrl) {
      setOptions([]);
      setStructureId(null);
      setIntervalId(null);
      return;
    }
    optionsAbortRef.current?.abort();
    const controller = new AbortController();
    optionsAbortRef.current = controller;
    setLoadingOptions(true);
    setOptionsError(null);
    (async () => {
      try {
        const response = await fetch(`${serverUrl.replace(/\/+$/, "")}/tonnetz/options`, {
          method: "GET",
          signal: controller.signal
        });
        if (!response.ok) {
          throw new Error(`Server responded with ${response.status}`);
        }
        const payload = (await response.json()) as TonnetzOptionsResponse;
        const structures = Array.isArray(payload.structures) ? payload.structures : [];
        setOptions(structures);
        const tilings = Array.isArray(payload.tilings) ? payload.tilings : [];
        setTilingOptions(tilings);
        const levels = Array.isArray(payload.levels) ? payload.levels : [];
        setLevelOptions(levels);
        setLevel((prev) => (levels.some((candidate) => candidate.value === prev) ? prev : 0));
        setTilingId((prev) =>
          prev && tilings.some((candidate) => candidate.id === prev) ? prev : tilings[0]?.id ?? null
        );
        const defaultStructure = resolveDefaultStructure(structures);
        if (defaultStructure) {
          setStructureId((prev) => prev ?? defaultStructure.id);
          if (defaultStructure.intervals.length > 0) {
            setIntervalId((prev) => prev ?? defaultStructure.intervals[0]!.id);
          }
        }
      } catch (err) {
        if (controller.signal.aborted) {
          return;
        }
        const message = err instanceof Error ? err.message : "Failed to load Tonnetz options.";
        setOptions([]);
        setStructureId(null);
        setIntervalId(null);
        setOptionsError(message);
      } finally {
        setLoadingOptions(false);
      }
    })();
    return () => {
      controller.abort();
    };
  }, [serverUrl]);

  useEffect(() => {
    if (structureOptions.length === 0) {
      return;
    }
    if (!structureId || !structureOptions.some((candidate) => candidate.id === structureId)) {
      const defaultStructure = resolveDefaultStructure(structureOptions);
      if (defaultStructure) {
        setStructureId(defaultStructure.id);
      }
    }
  }, [structureOptions, structureId]);

  useEffect(() => {
    if (!structureId) {
      return;
    }
    const structure = options.find((candidate) => candidate.id === structureId);
    if (!structure) {
      return;
    }
    if (!intervalId && structure.intervals.length > 0) {
      setIntervalId(structure.intervals[0]!.id);
      return;
    }
    if (intervalId && !structure.intervals.some((candidate) => candidate.id === intervalId)) {
      setIntervalId(structure.intervals[0]?.id ?? null);
    }
  }, [structureId, intervalId, options]);

  useEffect(() => {
    if (!serverUrl || !structureId || !intervalId) {
      setTiling(null);
      return;
    }
    // While the menus settle after a change of tiling, the type may not fit it yet.
    const structure = structureOptions.find((candidate) => candidate.id === structureId);
    const intervalOption = structure?.intervals.find((candidate) => candidate.id === intervalId);
    if (!structure || !intervalOption) {
      return;
    }
    tilingAbortRef.current?.abort();
    const controller = new AbortController();
    tilingAbortRef.current = controller;
    setLoadingTiling(true);
    setTilingError(null);
    (async () => {
      try {
        const payload: TonnetzTilingRequest = {
          structure: structure.label,
          interval: intervalOption.steps,
          degree,
          baseMidi: 60,
          ...(tilingId ? { tiling: tilingId } : {}),
          level: tilingHasLevels ? level : 0
        };
        const response = await fetch(`${serverUrl.replace(/\/+$/, "")}/tonnetz/tiling`, {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify(payload),
          signal: controller.signal
        });
        if (!response.ok) {
          throw new Error(`Server responded with ${response.status}`);
        }
        const tilingResponse = (await response.json()) as TonnetzTilingResponse;
        setTiling(tilingResponse);
      } catch (err) {
        if (controller.signal.aborted) {
          return;
        }
        const message = err instanceof Error ? err.message : "Failed to load Tonnetz tiling.";
        setTiling(null);
        setTilingError(message);
      } finally {
        setLoadingTiling(false);
      }
    })();
    return () => {
      controller.abort();
    };
  }, [
    serverUrl,
    structureId,
    intervalId,
    tilingId,
    level,
    degree,
    structureOptions,
    tilingHasLevels
  ]);

  const compileSequencerState = useCallback(
    async (nextState: TonnetzSequencerState): Promise<TonnetzSequencerResponse | null> => {
      const trimmedUrl = serverUrl.trim();
      if (!trimmedUrl) {
        setSequencerError("Server URL is not configured.");
        return null;
      }
      setIsSequencerApplying(true);
      setSequencerError(null);
      try {
        const response = await fetch(
          `${trimmedUrl.replace(/\/+$/, "")}/tonnetz/sequencer/compile`,
          {
            method: "POST",
            headers: { "Content-Type": "application/json" },
            body: JSON.stringify(nextState)
          }
        );
        if (!response.ok) {
          const message = await response.text();
          let errorMessage = message;
          try {
            const parsed = JSON.parse(message) as { error?: string };
            if (typeof parsed.error === "string") {
              errorMessage = parsed.error;
            }
          } catch {
            /* ignore malformed error bodies */
          }
          throw new Error(errorMessage !== "" ? errorMessage : `Sequencer compile failed (${response.status})`);
        }
        const data = (await response.json()) as TonnetzSequencerResponse;
        setSequencerState(data.state);
        sequencerStateRef.current = data.state;
        setSequencerResponse(data);
        setSequencerError(null);
        return data;
      } catch (error) {
        const message = error instanceof Error ? error.message : "Failed to compile sequencer.";
        setSequencerError(message);
        return null;
      } finally {
        setIsSequencerApplying(false);
      }
    },
    [serverUrl]
  );

  const applySequencerTileOperation = useCallback(
    async (polygon: TonnetzPolygonResponse) => {
      const trimmedUrl = serverUrl.trim();
      if (!trimmedUrl) {
        setSequencerError("Server URL is not configured.");
        return;
      }
      setIsSequencerApplying(true);
      setSequencerError(null);
      stopSequencerPlayback();
      try {
        const response = await fetch(
          `${trimmedUrl.replace(/\/+$/, "")}/tonnetz/sequencer/apply-operation`,
          {
            method: "POST",
            headers: { "Content-Type": "application/json" },
            body: JSON.stringify({
              state: sequencerStateRef.current,
              operation: sequencerOperation,
              tileVertexCoordinates: polygon.vertexCoordinates
            })
          }
        );
        if (!response.ok) {
          const message = await response.text();
          let errorMessage = message;
          try {
            const parsed = JSON.parse(message) as { error?: string };
            if (typeof parsed.error === "string") {
              errorMessage = parsed.error;
            }
          } catch {
            /* ignore malformed error bodies */
          }
          throw new Error(errorMessage !== "" ? errorMessage : `Sequencer update failed (${response.status})`);
        }
        const data = (await response.json()) as TonnetzSequencerResponse;
        setSequencerState(data.state);
        sequencerStateRef.current = data.state;
        setSequencerResponse(data);
      } catch (error) {
        const message = error instanceof Error ? error.message : "Failed to update sequencer.";
        setSequencerError(message);
      } finally {
        setIsSequencerApplying(false);
      }
    },
    [sequencerOperation, serverUrl, stopSequencerPlayback]
  );

  const updateSequencerState = useCallback(
    (updater: (state: TonnetzSequencerState) => TonnetzSequencerState) => {
      stopSequencerPlayback();
      const nextState = updater(sequencerStateRef.current);
      setSequencerState(nextState);
      sequencerStateRef.current = nextState;
      void compileSequencerState(nextState);
    },
    [compileSequencerState, stopSequencerPlayback]
  );

  useEffect(() => {
    void compileSequencerState(sequencerStateRef.current);
  }, [compileSequencerState]);

  useEffect(() => {
    const coordinates = (tiling?.vertices ?? [])
      .map((vertex) => vertex.coordinate.slice(0, 4))
      .filter((coord) => coord.length === 4);
    if (coordinates.length === 0) {
      return;
    }
    const minima = [0, 1, 2, 3].map((index) =>
      Math.min(...coordinates.map((coord) => coord[index] ?? 0))
    );
    const maxima = [0, 1, 2, 3].map((index) =>
      Math.max(...coordinates.map((coord) => coord[index] ?? 0))
    );
    const current = sequencerStateRef.current;
    if (
      Array.isArray(current.labelVertices) &&
      current.labelVertices.length === coordinates.length &&
      current.labelVertices.every((coord, index) => equalNumberArrays(coord, coordinates[index] ?? [])) &&
      equalNumberArrays(current.coordinateMinima, minima) &&
      equalNumberArrays(current.coordinateMaxima, maxima)
    ) {
      return;
    }
    const nextState = {
      ...current,
      labelVertices: coordinates,
      coordinateMinima: minima,
      coordinateMaxima: maxima
    };
    setSequencerState(nextState);
    sequencerStateRef.current = nextState;
    void compileSequencerState(nextState);
  }, [compileSequencerState, tiling]);

  const vertexPositionLookup = useMemo(() => {
    if (!tiling) {
      return new Map<string, [number, number]>();
    }
    const mapping = new Map<string, [number, number]>();
    tiling.polygons.forEach((polygon) => {
      polygon.vertexCoordinates.forEach((coord, index) => {
        const key = coordinateKey(coord);
        if (!mapping.has(key) && polygon.faceVertices[index]) {
          mapping.set(key, polygon.faceVertices[index]!);
        }
      });
    });
    return mapping;
  }, [tiling]);

  // A key carries what it sounds: one note for each corner of a tile, a triad at a corner
  // of the honeycomb, one note for a hexagon.
  const buildChordLabels = useCallback(
    (polygon: TonnetzPolygonResponse, transpose: number) => {
      const pitchClassNames = dedupeOrdered(
        polygon.pitchClasses.map((pitchClass) => pitchClassNameFromNumber(pitchClass + transpose))
      );

      const noteNames = dedupeOrdered(
        polygon.midiNotes.map((midi, index) => {
          const tetrads = temperedLetter({ midi, tempered: polygon.tempered?.[index] }, transpose);
          return (
            `${midiToNoteName(midi + transpose)}${formatCents(polygon.cents?.[index])}` +
            (tetrads ? ` (Tetrads ${tetrads})` : "")
          );
        })
      );

      return { pitchClassNames, noteNames };
    },
    []
  );

  const fetchChordName = useCallback(
    async (pitchClasses: number[], transpose: number): Promise<ChordNameInfo> => {
      const cache = chordNameCacheRef.current;
      const transposed = Array.from(
        new Set(pitchClasses.map((value) => normalisePitchClass(value + transpose)))
      ).sort((a, b) => a - b);
      const cacheKey = transposed.join("-");
      if (cache.has(cacheKey)) {
        return cache.get(cacheKey)!;
      }

      const defaultInfo: ChordNameInfo = { name: null, aliases: [] };
      const trimmedUrl = serverUrl.trim();
      if (!trimmedUrl) {
        cache.set(cacheKey, defaultInfo);
        return defaultInfo;
      }

      try {
        const response = await fetch(`${trimmedUrl.replace(/\/+$/, "")}/fretboard/chord-names`, {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify({
            noteSets: [
              {
                id: "tonnetz",
                pitchClasses: transposed
              }
            ]
          })
        });
        if (!response.ok) {
          throw new Error(`Chord name lookup failed (${response.status})`);
        }
        const data = (await response.json()) as {
          chordNames?: Array<{ id: string; name: string | null; aliases: string[] }>;
        };
        const entry =
          Array.isArray(data.chordNames) && data.chordNames.length > 0
            ? data.chordNames.find((item) => item.id === "tonnetz") ?? data.chordNames[0]
            : undefined;
        const info: ChordNameInfo = {
          name: entry?.name ?? null,
          aliases: entry?.aliases ?? []
        };
        cache.set(cacheKey, info);
        return info;
      } catch (error) {
        cache.set(cacheKey, defaultInfo);
        return defaultInfo;
      }
    },
    [serverUrl]
  );

  const recordChord = useCallback(
    (
      baseMidiNotes: number[],
      midiNotes: number[],
      labels: { pitchClassNames: string[]; noteNames: string[] },
      fallback: ChordNameInfo,
      transpose: number
    ): string | null => {
      if (!isRecording) {
        return null;
      }
      const entry: RecordedChord = {
        id: `${Date.now()}-${Math.random().toString(36).slice(2, 10)}`,
        baseMidiNotes: baseMidiNotes.map(clampMidi),
        midiNotes: midiNotes.map(clampMidi),
        pitchClassNames: [...labels.pitchClassNames],
        noteNames: [...labels.noteNames],
        chordName: fallback.name,
        aliases: [...fallback.aliases],
        transpose
      };
      setRecordedChords((prev) => [...prev, entry]);
      const startTime = recordingStartRef.current;
      if (startTime != null) {
        const timestamp = performance.now();
        endActiveChord(timestamp);
        recordingEventsRef.current.push({
          type: "chord-on",
          at: Math.max(0, timestamp - startTime),
          id: entry.id,
          notes: entry.midiNotes
        });
        activeChordRecordingRef.current = {
          id: entry.id,
          startedAt: timestamp,
          notes: entry.midiNotes
        };
      }
      return entry.id;
    },
    [endActiveChord, isRecording]
  );

  const selectedSequencerVertexKeys = useMemo(
    () => new Set((sequencerResponse?.activeVertices ?? []).map(coordinateKey)),
    [sequencerResponse]
  );

  const sequencerVertexOnsetLabels = useMemo(() => {
    const labels = new Map<string, string>();
    (sequencerResponse?.vertexOnsets ?? []).forEach((entry) => {
      const label = Array.from(new Set(entry.beats.map((beat) => Number(beat.toFixed(6)))))
        .sort((a, b) => a - b)
        .map(formatSequencerBeat)
        .filter((value) => value.length > 0)
        .join("/");
      if (label.length > 0) {
        labels.set(coordinateKey(entry.coordinate), label);
      }
    });
    return labels;
  }, [sequencerResponse]);

  const handleSequencerPlay = useCallback(() => {
    const response = sequencerResponseRef.current ?? sequencerResponse;
    if (!sequencerStateRef.current.enabled) {
      setSequencerError("Enable the sequencer before playback.");
      return;
    }
    if (!response || response.totalBeats <= 0) {
      setSequencerError("Select sequencer vertices before playback.");
      return;
    }
    startSequencerPlayback(response);
  }, [sequencerResponse, startSequencerPlayback]);

  const handleSequencerStop = useCallback(() => {
    stopSequencerPlayback();
  }, [stopSequencerPlayback]);

  const handleSequencerClear = useCallback(() => {
    updateSequencerState((state) => ({
      ...state,
      selectedVertices: []
    }));
    setSequencerActiveVertexKeys(new Set());
  }, [updateSequencerState]);

  useEffect(() => {
    const renderGraph = (
      container: HTMLDivElement | null,
      isSequencerView: boolean
    ): (() => void) | null => {
      if (!container) {
        return null;
      }
      if (activeView !== "tonnetz") {
        d3.select(container).selectAll("svg").remove();
        return null;
      }
      d3.select(container).selectAll("svg").remove();
      if (!tiling) {
        return null;
      }

    const allVertices = tiling.polygons.flatMap((polygon) => polygon.faceVertices);
    if (allVertices.length === 0) {
      return null;
    }
    const xExtent = d3.extent(allVertices, (d: [number, number]) => d[0]);
    const yExtent = d3.extent(allVertices, (d: [number, number]) => d[1]);
    if (xExtent[0] === undefined || xExtent[1] === undefined || yExtent[0] === undefined || yExtent[1] === undefined) {
      return null;
    }
    const xMin = xExtent[0]!;
    const xMax = xExtent[1]!;
    const yMin = yExtent[0]!;
    const yMax = yExtent[1]!;
    const spanX = xMax - xMin || 1;
    const spanY = yMax - yMin || 1;

    const structureLabel = (tiling.structure ?? "").toLowerCase();
    const isGeneralized = structureLabel.includes("generalized");
    const isTetrad = structureLabel.includes("tetrad");

    const containerRect = container.getBoundingClientRect();
    let measuredWidth = Number.isFinite(containerRect.width) ? containerRect.width : SVG_SIZE;
    let measuredHeight = Number.isFinite(containerRect.height) ? containerRect.height : SVG_SIZE;
    if (measuredWidth <= 0) {
      measuredWidth = SVG_SIZE;
    }
    if (measuredHeight <= 0) {
      measuredHeight = measuredWidth;
    }

    let width = measuredWidth;
    let height = measuredHeight;

    const effectivePadding = isGeneralized ? 0 : SVG_PADDING;
    let innerWidth = Math.max(width - effectivePadding * 2, 1);
    let innerHeight = Math.max(height - effectivePadding * 2, 1);

    let scaleMultiplier = isGeneralized ? 1 : 2.25;
    if (isTetrad) {
      scaleMultiplier *= 0.5;
    }

    let scale: number;

    if (isGeneralized) {
      const availableInnerWidth = innerWidth;
      scale = availableInnerWidth / spanX;
      const requiredInnerHeight = spanY * scale;
      innerHeight = Math.max(requiredInnerHeight, 1);
      height = innerHeight + effectivePadding * 2;
      width = availableInnerWidth + effectivePadding * 2;
      innerWidth = availableInnerWidth;
    } else {
      let baseScale = Math.min(innerWidth / spanX, innerHeight / spanY);
      scale = baseScale * scaleMultiplier;

      const requiredInnerWidth = spanX * scale;
      const requiredInnerHeight = spanY * scale;
      if (requiredInnerWidth > innerWidth) {
        innerWidth = requiredInnerWidth;
        width = innerWidth + effectivePadding * 2;
      }
      if (requiredInnerHeight > innerHeight) {
        innerHeight = requiredInnerHeight;
        height = innerHeight + effectivePadding * 2;
      }

      baseScale = Math.min(innerWidth / spanX, innerHeight / spanY);
      scale = Math.min(scale, baseScale);
    }

    const offsetX = (innerWidth - spanX * scale) / 2;
    const offsetY = (innerHeight - spanY * scale) / 2;
    const projectX = (value: number) => offsetX + (value - xMin) * scale;
    const projectY = (value: number) => offsetY + (yMax - value) * scale;

    const svg = d3
      .select(container)
      .append("svg")
      .attr("width", width)
      .attr("height", height)
      .attr("viewBox", `0 0 ${width} ${height}`)
      .attr("preserveAspectRatio", "xMidYMid meet")
      .attr("class", "tonnetz-svg")
      .style("width", "100%")
      .style("height", "auto");

    svgRef.current = svg.node();

    const root = svg
      .append("g")
      .attr("class", "tonnetz-root")
      .attr("transform", `translate(${effectivePadding}, ${effectivePadding})`);

    const polygonLayer = root.append("g").attr("class", "tonnetz-polygons");
    const tileNoteLayer = root.append("g").attr("class", "tonnetz-tile-notes");
    const vertexLayer = root.append("g").attr("class", "tonnetz-vertices");

    const lineGenerator = d3
      .line()
      .x((d: [number, number]) => projectX(d[0]))
      .y((d: [number, number]) => projectY(d[1]))
      .curve(d3.curveLinearClosed);

    const colorScale = d3.scaleSequential(d3.interpolatePuBuGn).domain([0, 1]);

    const polygonSelection = polygonLayer
      .selectAll("path")
      .data(tiling.polygons)
      .join("path")
      .attr("d", (d: TonnetzPolygonResponse) => lineGenerator(d.faceVertices) ?? "")
      .attr("fill", "#ffffff")
      .attr("stroke", "#6b7280")
      .attr("stroke-width", 1.5)
      .attr("class", "tonnetz-key")
      .attr("cursor", keyCursor(synthStatusRef.current));

    // A tile with notes of its own shows them in its middle.
    const middleOf = (points: [number, number][]): [number, number] => [
      points.reduce((sum, point) => sum + point[0], 0) / Math.max(points.length, 1),
      points.reduce((sum, point) => sum + point[1], 0) / Math.max(points.length, 1)
    ];
    const tileNoteSelection = tileNoteLayer
      .selectAll("text")
      .data(tiling.polygons.filter((polygon) => polygon.ownNotes === true))
      .join("text")
      .attr("x", (d: TonnetzPolygonResponse) => projectX(middleOf(d.faceVertices)[0]))
      .attr("y", (d: TonnetzPolygonResponse) => projectY(middleOf(d.faceVertices)[1]) + 4)
      .attr("text-anchor", "middle")
      .attr("font-size", (d: TonnetzPolygonResponse) => (d.midiNotes.length > 1 ? "11px" : "14px"))
      .attr("fill", "#4b5563")
      .attr("pointer-events", "none")
      .text((d: TonnetzPolygonResponse) =>
        dedupeOrdered(
          d.pitchClasses.map((pitchClass) =>
            pitchClassNameFromNumber(pitchClass + transposeSemitones)
          )
        ).join(" ")
      );

    // What a corner is called: its note, and the kind of chord where it is one.
    const cornerName = (d: VertexRenderDatum): string =>
      pitchClassNameFromNumber(d.vertex.pitchClass + transposeSemitones) + (d.vertex.suffix ?? "");
    // A corner that is a key is drawn larger, and as wide as its name needs: round for a
    // note or a triad, a pill for a seventh chord.
    const cornerHeight = (d: VertexRenderDatum): number => (d.vertex.key ? 26 : 20);
    const cornerWidth = (d: VertexRenderDatum): number => {
      if (!d.vertex.key) {
        return 20;
      }
      const letters = cornerName(d).length;
      return letters <= 3 ? 26 : 6 + 7 * letters;
    };
    const sizeCorners = (
      selection: any,
      grown: (d: VertexRenderDatum) => boolean
    ): void => {
      const extra = (d: VertexRenderDatum): number => (grown(d) ? 6 : 0);
      selection
        .attr("x", (d: VertexRenderDatum) => projectX(d.position[0]) - (cornerWidth(d) + extra(d)) / 2)
        .attr("y", (d: VertexRenderDatum) => projectY(d.position[1]) - (cornerHeight(d) + extra(d)) / 2)
        .attr("width", (d: VertexRenderDatum) => cornerWidth(d) + extra(d))
        .attr("height", (d: VertexRenderDatum) => cornerHeight(d) + extra(d))
        .attr("rx", (d: VertexRenderDatum) => (cornerHeight(d) + extra(d)) / 2);
    };

    const vertexData: VertexRenderDatum[] = tiling.vertices
      .map((vertex) => {
        const position = vertexPositionLookup.get(coordinateKey(vertex.coordinate));
        if (!position) {
          return null;
        }
        return { vertex, position };
      })
      .filter((value): value is VertexRenderDatum => value !== null);

    const vertexSelection = vertexLayer
      .selectAll("rect")
      .data(vertexData)
      .join("rect")
      .attr("stroke", "#4b5563")
      .attr("stroke-width", 1.5)
      .attr("fill", "#ffffff")
      .attr("class", (d: VertexRenderDatum) => (d.vertex.key ? "tonnetz-key" : null))
      .attr("cursor", (d: VertexRenderDatum) =>
        d.vertex.key ? keyCursor(synthStatusRef.current) : null
      );
    sizeCorners(vertexSelection, () => false);
    vertexSelection
      .selectAll("title")
      .data((d: VertexRenderDatum) => [d])
      .join("title")
      .text((d: VertexRenderDatum) => {
        if (d.vertex.key) {
          return d.vertex.key.midiNotes
            .map((note) => midiToNoteName(note + transposeSemitones))
            .join(" ");
        }
        const name = midiToNoteName(d.vertex.midi + transposeSemitones);
        const ratio = d.vertex.ratio ? `, ${d.vertex.ratio} above the base note` : "";
        const tetrads = temperedLetter(d.vertex, transposeSemitones);
        const drifted = tetrads ? `; Tetrads sounds ${tetrads} here` : "";
        return `${name}${formatCents(d.vertex.cents)}${ratio}${drifted}`;
      });

    const sequencerOnsetLabels = sequencerVertexOnsetLabels;
    const vertexLabelSelection = vertexLayer
      .selectAll("text")
      .data(vertexData)
      .join("text")
      .attr("x", (d: VertexRenderDatum) => projectX(d.position[0]))
      .attr("y", (d: VertexRenderDatum) => projectY(d.position[1]) + 3)
      .attr("text-anchor", "middle")
      .attr("font-size", isSequencerView ? "7px" : "11px")
      .attr("fill", "#374151")
      .attr("pointer-events", "none")
      .text((d: VertexRenderDatum) =>
        isSequencerView
          ? sequencerOnsetLabels.get(coordinateKey(d.vertex.coordinate)) ?? ""
          : cornerName(d)
      );

    // Where pure tuning has drifted to another letter, the Tetrads letter sits beside the corner.
    vertexLayer
      .selectAll("text.tonnetz-tempered-letter")
      .data(
        isSequencerView
          ? []
          : vertexData.filter(
              (d: VertexRenderDatum) => temperedLetter(d.vertex, transposeSemitones) != null
            )
      )
      .join("text")
      .attr("class", "tonnetz-tempered-letter")
      .attr("x", (d: VertexRenderDatum) => projectX(d.position[0]) + 11)
      .attr("y", (d: VertexRenderDatum) => projectY(d.position[1]) + 14)
      .attr("text-anchor", "start")
      .attr("font-size", "8px")
      .attr("fill", "#6b7280")
      .attr("pointer-events", "none")
      .text((d: VertexRenderDatum) => temperedLetter(d.vertex, transposeSemitones) ?? "");

    let activePolygon: TonnetzPolygonResponse | null = null;
    let pointerDown = false;

    const pitchClassSet = (polygon: TonnetzPolygonResponse): Set<number> =>
      new Set(polygon.pitchClasses.map((value) => normalisePitchClass(value + transposeSemitones)));
    const midiSetForPolygon = (polygon: TonnetzPolygonResponse): Set<number> =>
      new Set(polygon.midiNotes.map((value) => clampMidi(value + transposeSemitones)));

    const updatePolygonStyles = (selected: TonnetzPolygonResponse | null) => {
      if (isSequencerView) {
        const activeKeys = sequencerActiveVertexKeysRef.current;
        const selectedKeys = selectedSequencerVertexKeysRef.current;
        // Tiles are the selection indicator: a tile stays colored while it is
        // selected ("clicked on"). Tiles never animate during playback.
        polygonSelection.attr("fill", (polygon: TonnetzPolygonResponse) =>
          polygon.vertexCoordinates.some((coord) => selectedKeys.has(coordinateKey(coord)))
            ? "#ccfbf1"
            : "#ffffff"
        );
        polygonSelection.attr("stroke", (polygon: TonnetzPolygonResponse) =>
          polygon.vertexCoordinates.some((coord) => selectedKeys.has(coordinateKey(coord)))
            ? "#0f766e"
            : "#6b7280"
        );
        polygonSelection.attr("stroke-width", (polygon: TonnetzPolygonResponse) =>
          polygon.vertexCoordinates.some((coord) => selectedKeys.has(coordinateKey(coord))) ? 2 : 1.5
        );
        // Vertices show the GLOBAL onset pattern: any vertex that would trigger
        // at the current time lights up (amber, enlarged) for its gate —
        // regardless of whether it is selected — so the whole tonnetz's onset
        // pattern at time t is visible.
        vertexSelection.attr("fill", (d: VertexRenderDatum) =>
          activeKeys.has(coordinateKey(d.vertex.coordinate)) ? "#facc15" : "#ffffff"
        );
        vertexSelection.attr("stroke", (d: VertexRenderDatum) =>
          activeKeys.has(coordinateKey(d.vertex.coordinate)) ? "#ca8a04" : "#4b5563"
        );
        sizeCorners(vertexSelection, (d: VertexRenderDatum) =>
          activeKeys.has(coordinateKey(d.vertex.coordinate))
        );
        vertexLabelSelection.text((d: VertexRenderDatum) =>
          sequencerVertexOnsetLabelsRef.current.get(coordinateKey(d.vertex.coordinate)) ?? ""
        );
        return;
      }
      if (!selected) {
        polygonSelection.attr("fill", "#ffffff");
        vertexSelection.attr("fill", "#ffffff");
        tileNoteSelection.attr("fill", "#4b5563");
        return;
      }
      const selectedPitchClasses = pitchClassSet(selected);
      const sharedWithSelected = (polygon: TonnetzPolygonResponse): number => {
        const comparison = pitchClassSet(polygon);
        let overlap = 0;
        selectedPitchClasses.forEach((value) => {
          if (comparison.has(value)) {
            overlap += 1;
          }
        });
        return selectedPitchClasses.size === 0 ? 0 : overlap / selectedPitchClasses.size;
      };
      polygonSelection.attr("fill", (polygon: TonnetzPolygonResponse) => {
        const ratio = sharedWithSelected(polygon);
        return ratio === 0 ? "#ffffff" : colorScale(ratio);
      });
      // A tile's name turns white where the tile is coloured dark.
      tileNoteSelection.attr("fill", (polygon: TonnetzPolygonResponse) =>
        sharedWithSelected(polygon) > 0.5 ? "#ffffff" : "#4b5563"
      );

      // A corner lights up when all it sounds is in the key pressed, or the key pressed is
      // all within it: the corners of a tile, the triad pressed, the six triads of a hexagon.
      const selectedMidi = midiSetForPolygon(selected);
      vertexSelection.attr("fill", (d: VertexRenderDatum) => {
        const sounds = (d.vertex.key?.midiNotes ?? [d.vertex.midi]).map((value) =>
          clampMidi(value + transposeSemitones)
        );
        return sounds.every((note) => selectedMidi.has(note)) ||
          Array.from(selectedMidi).every((note) => sounds.includes(note))
          ? "#facc15"
          : "#ffffff";
      });
    };

	    const activatePolygon = (polygon: TonnetzPolygonResponse) => {
	      // The pitches to sound: in pure tuning they lie between semitones.
	      const baseMidiNotes = (polygon.pitches ?? polygon.midiNotes).map((value) => clampMidi(value));
	      const transposedMidi = baseMidiNotes.map((value) => clampMidi(value + transposeSemitones));
	      const labels = buildChordLabels(polygon, transposeSemitones);
	      const sequencerPitchOnly = sequencerStateRef.current.enabled;
	      const fallbackInfo: ChordNameInfo = {
	        name: null,
	        aliases: []
	      };
	      stopLoopPlayback();
	      if (!sequencerPitchOnly) {
	        stopChord();
	      }
	      pressedKeyboardNotesRef.current.clear();
      pointerActiveRef.current = true;
      activePolygon = polygon;
      activePolygonRef.current = polygon;
      activeChordNotesRef.current = transposedMidi;
      sequencerPitchNotesRef.current = transposedMidi;
      sequencerPitchSnapshotRef.current = {
        baseMidiNotes,
        midiNotes: transposedMidi,
        labels,
        chordName: fallbackInfo.name,
        aliases: [...fallbackInfo.aliases],
        transpose: transposeSemitones
      };
      updatePolygonStyles(polygon);
      setCurrentChordDescription({
        name: fallbackInfo.name,
        aliases: [...fallbackInfo.aliases],
        pitchClassNames: [...labels.pitchClassNames],
        noteNames: [...labels.noteNames],
        transpose: transposeSemitones
      });
	      const recordedId = sequencerPitchOnly
	        ? null
	        : recordChord(
	            baseMidiNotes,
	            transposedMidi,
	            labels,
	            fallbackInfo,
	            transposeSemitones
	          );

	      if (!sequencerPitchOnly) {
	        void Promise.all([ensureMidiOut(), ensureMidiMixerOut()])
	          .then(([synthOut, mixerOut]) => {
	            if (activePolygon !== polygon) {
	              return;
	            }
	            if (!synthOut && !mixerOut) {
	              return;
	            }
	            if (!keyboardTriggerEnabledRef.current) {
	              playChord(transposedMidi);
	            }
	          })
	          .catch(() => {
	            /* ignore synth initialisation errors here */
	          });
	      }

      fetchChordName(polygon.pitchClasses, transposeSemitones)
        .then((info) => {
          const resolvedName = info.name ?? fallbackInfo.name ?? null;
          const resolvedAliases =
            info.aliases.length > 0 ? info.aliases : fallbackInfo.aliases;
          if (recordedId) {
            setRecordedChords((prev) =>
              prev.map((entry) =>
                entry.id === recordedId
                  ? {
                      ...entry,
                      chordName: resolvedName,
                      aliases: [...resolvedAliases]
                    }
                  : entry
              )
            );
          }
          if (activePolygon === polygon) {
            sequencerPitchSnapshotRef.current = {
              baseMidiNotes,
              midiNotes: transposedMidi,
              labels,
              chordName: resolvedName,
              aliases: [...resolvedAliases],
              transpose: transposeSemitones
            };
            setCurrentChordDescription({
              name: resolvedName,
              aliases: [...resolvedAliases],
              pitchClassNames: [...labels.pitchClassNames],
              noteNames: [...labels.noteNames],
              transpose: transposeSemitones
            });
          }
        })
        .catch(() => {
          // leave fallback naming
        });
    };

    const clearActive = () => {
      activePolygon = null;
      pointerDown = false;
      pointerActiveRef.current = false;
      pressedKeyboardNotesRef.current.clear();
      updatePolygonStyles(null);
      if (!isSequencerView) {
        activePolygonRef.current = null;
        activeChordNotesRef.current = [];
        sequencerPitchNotesRef.current = [];
        sequencerPitchSnapshotRef.current = null;
        stopChord();
        if (recordingStartRef.current != null) {
          endActiveChord(performance.now());
        }
        setCurrentChordDescription(null);
      }
    };

    // A glide stays on the kind of key it started on: from corner to corner it crosses
    // tiles, and they stay silent.
    let glideKind: "tile" | "corner" | null = null;
    const pressKey = (
      event: PointerEvent,
      polygon: TonnetzPolygonResponse,
      kind: "tile" | "corner"
    ) => {
      event.preventDefault();
      glideKind = kind;
      pointerDown = true;
      pointerActiveRef.current = true;
      if (isSequencerView) {
        if (!sequencerStateRef.current.enabled) {
          setSequencerError("Enable the sequencer before editing tiles.");
          pointerDown = false;
          pointerActiveRef.current = false;
          return;
        }
        void applySequencerTileOperation(polygon);
        updatePolygonStyles(activePolygon);
        return;
      }
      activatePolygon(polygon);
    };
    const glideOntoKey = (polygon: TonnetzPolygonResponse, kind: "tile" | "corner") => {
      if (pointerDown && !isSequencerView && kind === glideKind) {
        activatePolygon(polygon);
      }
    };

    polygonSelection.on("pointerdown", (event: PointerEvent, polygon: TonnetzPolygonResponse) =>
      pressKey(event, polygon, "tile")
    );
    polygonSelection.on("pointerenter", (_event: PointerEvent, polygon: TonnetzPolygonResponse) =>
      glideOntoKey(polygon, "tile")
    );

    // Where corners are keys, a corner is pressed like a tile.
    vertexSelection
      .filter((d: VertexRenderDatum) => d.vertex.key != null)
      .on("pointerdown", (event: PointerEvent, d: VertexRenderDatum) =>
        pressKey(event, d.vertex.key!, "corner")
      )
      .on("pointerenter", (_event: PointerEvent, d: VertexRenderDatum) =>
        glideOntoKey(d.vertex.key!, "corner")
      );

    svg.on("pointerup pointerleave pointercancel", () => {
      clearActive();
    });

    if (isSequencerView) {
      sequencerRepaintRef.current = () => updatePolygonStyles(null);
      // Paint selection/active highlights for the freshly built graph.
      updatePolygonStyles(null);
    }

    return () => {
      if (isSequencerView) {
        sequencerRepaintRef.current = null;
      }
      clearActive();
      svg.remove();
    };
    };

    const cleanups: Array<() => void> = [];
    if (activeView === "tonnetz") {
      const pitchCleanup = renderGraph(containerRef.current, false);
      const sequencerCleanup = sequencerState.enabled
        ? renderGraph(sequencerContainerRef.current, true)
        : null;
      if (!sequencerState.enabled) {
        d3.select(sequencerContainerRef.current).selectAll("svg").remove();
      }
      if (pitchCleanup) {
        cleanups.push(pitchCleanup);
      }
      if (sequencerCleanup) {
        cleanups.push(sequencerCleanup);
      }
    } else {
      d3.select(containerRef.current).selectAll("svg").remove();
      d3.select(sequencerContainerRef.current).selectAll("svg").remove();
    }

    return () => {
      cleanups.forEach((cleanup) => cleanup());
    };
  }, [
    tiling,
    playChord,
    stopChord,
    vertexPositionLookup,
    buildChordLabels,
    recordChord,
    fetchChordName,
    ensureMidiOut,
    ensureMidiMixerOut,
    transposeSemitones,
    endActiveChord,
    stopLoopPlayback,
    activeView,
    keyboardTriggerEnabled,
    sequencerState.enabled,
    sequencerVertexOnsetLabels,
    applySequencerTileOperation,
    stopSequencerPlayback
  ]);

  // The pointer over a key shows whether the synth failed. Only the pointer changes: the
  // picture stays, and so does a key being held.
  useEffect(() => {
    [containerRef.current, sequencerContainerRef.current].forEach((container) => {
      if (container) {
        d3.select(container).selectAll(".tonnetz-key").attr("cursor", keyCursor(synthStatus));
      }
    });
  }, [synthStatus]);

  // Repaint sequencer highlights in place (no full SVG rebuild) whenever the
  // selected tiles or the currently-sounding onset vertices change.
  useEffect(() => {
    sequencerActiveVertexKeysRef.current = sequencerActiveVertexKeys;
    selectedSequencerVertexKeysRef.current = selectedSequencerVertexKeys;
    sequencerVertexOnsetLabelsRef.current = sequencerVertexOnsetLabels;
    sequencerRepaintRef.current?.();
  }, [sequencerActiveVertexKeys, selectedSequencerVertexKeys, sequencerVertexOnsetLabels]);

  const intervalOptions =
    structureOptions.find((candidate) => candidate.id === structureId)?.intervals ?? [];
  const activeStructure = structureOptions.find((candidate) => candidate.id === structureId) ?? null;
  // The generalized types draw their own triangular grid and take no tiling.
  const structureHasOwnGrid = /generalized/i.test(activeStructure?.label ?? "");
  const activeInterval = intervalOptions.find((entry) => entry.id === intervalId) ?? null;
  const activeIntervalSteps = activeInterval ? activeInterval.steps.join("-") : null;
  const structureInterpretation = useMemo(() => {
    if (!activeStructure) {
      return null;
    }
    if (/modal/i.test(activeStructure.label)) {
      return "Modal (scale degrees)";
    }
    if (/chromatic/i.test(activeStructure.label)) {
      return "Chromatic (semitones)";
    }
    return null;
  }, [activeStructure]);
  const structureSummary =
    activeInterval != null
      ? `${activeInterval.label}${
          activeIntervalSteps && activeInterval.steps.length <= 4 ? ` (${activeIntervalSteps})` : ""
        }`
      : "—";

  const toggleRecording = () => {
    if (isRecording) {
      finishRecordingSession();
      setIsRecording(false);
    } else {
      startRecordingSession();
      setIsRecording(true);
    }
  };

  const handleRenderLoop = () => {
    if (isRecording) {
      return;
    }
    const snapshot = lastRecordingRef.current;
    if (!snapshot || snapshot.length === 0) {
      setPlaybackError("Record a stack before rendering playback.");
      return;
    }
    void submitRecording(snapshot);
  };

  useEffect(() => {
    const previous = previousPlaybackOptionsRef.current;
    const appliedTrimStart =
      activeTrimWindow != null ? Number(activeTrimWindow.startSeconds.toFixed(4)) : null;
    const appliedTrimEnd =
      activeTrimWindow != null ? Number(activeTrimWindow.endSeconds.toFixed(4)) : null;
    if (
      previous.quantization === quantizationOption &&
      previous.meterBeats === meterBeatsInput &&
      previous.meterUnit === meterUnitInput &&
      previous.tempo === tempoBpm &&
      previous.trimStart === appliedTrimStart &&
      previous.trimEnd === appliedTrimEnd
    ) {
      return;
    }
    previousPlaybackOptionsRef.current = {
      quantization: quantizationOption,
      meterBeats: meterBeatsInput,
      meterUnit: meterUnitInput,
      tempo: tempoBpm,
      trimStart: appliedTrimStart,
      trimEnd: appliedTrimEnd
    };
    if (isRecording || isRenderingPlayback) {
      return;
    }
    const snapshot = lastRecordingRef.current;
    if (!snapshot || snapshot.length === 0) {
      return;
    }
    void submitRecording(snapshot);
  }, [
    isRecording,
    isRenderingPlayback,
    meterBeatsInput,
    meterUnitInput,
    quantizationOption,
    submitRecording,
    tempoBpm,
    activeTrimWindow
  ]);

  const sequencerSelectedCount = sequencerResponse?.activeVertices.length ?? sequencerState.selectedVertices.length;
  const sequencerPitchGateCount = sequencerResponse?.pitchGateOnsets.length ?? 0;
  const sequencerMidiEventCount = sequencerResponse?.midiEvents.length ?? 0;
  const sequencerTotalBeats = sequencerResponse?.totalBeats ?? 0;
  const sequencerEnabled = sequencerState.enabled;

  const handleSequencerDurationChange = (dimension: SequencerDimension, duration: string) => {
    updateSequencerState((state) => ({
      ...state,
      durations: {
        ...state.durations,
        [dimension]: duration
      }
    }));
  };

  const handleSequencerGateChange = (dimension: SequencerDimension, gate: string) => {
    updateSequencerState((state) => ({
      ...state,
      gates: {
        ...(state.gates ?? createDefaultSequencerGates()),
        [dimension]: gate
      }
    }));
  };

  const handleSequencerPitchRouteChange = (
    slotIndex: number,
    dimension: SequencerDimension,
    checked: boolean
  ) => {
    updateSequencerState((state) => {
      const route = state.pitchRoute.slice(0, 4);
      while (route.length < 4) {
        route.push([]);
      }
      const current = new Set(route[slotIndex] ?? []);
      if (checked) {
        current.add(dimension);
      } else {
        current.delete(dimension);
      }
      route[slotIndex] = SEQUENCER_DIMENSIONS.filter((candidate) => current.has(candidate));
      return {
        ...state,
        pitchRoute: route
      };
    });
  };

  const handleSequencerMidiRouteChange = (
    dimension: SequencerDimension,
    updater: (route: SequencerMidiRoute) => SequencerMidiRoute
  ) => {
    updateSequencerState((state) => ({
      ...state,
      midiRoutes: {
        ...state.midiRoutes,
        [dimension]: updater(state.midiRoutes[dimension])
      }
    }));
  };

  const clearRecorded = () => {
    stopLoopPlayback();
    stopSequencerPlayback();
    playbackAbortRef.current?.abort();
    playbackAbortRef.current = null;
    setIsRenderingPlayback(false);
    setRecordedChords([]);
    setRenderedPlayback(null);
    setPlaybackError(null);
    setActiveTrimWindow(null);
    setPendingTrimWindow(null);
    setGridOverlayMode("seconds");
    setSnapToSubdivision(false);
    resetRecordingState();
    lastRecordingRef.current = null;
  };

  return (
    <div className="tonnetz-widget">
      <div className="tonnetz-control-sections">
        <div className="tonnetz-controls">
          <div className="tonnetz-controls-tabs" role="tablist">
            <button
              type="button"
              className={activeControlTab === "structure" ? "tonnetz-controls-tab active" : "tonnetz-controls-tab"}
              role="tab"
              aria-selected={activeControlTab === "structure"}
              onClick={() => setActiveControlTab("structure")}
            >
              Structure
            </button>
            <button
              type="button"
              className={activeControlTab === "midi" ? "tonnetz-controls-tab active" : "tonnetz-controls-tab"}
              role="tab"
              aria-selected={activeControlTab === "midi"}
              onClick={() => setActiveControlTab("midi")}
            >
              MIDI
            </button>
            <button
              type="button"
              className={activeControlTab === "render" ? "tonnetz-controls-tab active" : "tonnetz-controls-tab"}
              role="tab"
              aria-selected={activeControlTab === "render"}
              onClick={() => setActiveControlTab("render")}
            >
              Render
            </button>
            <button
              type="button"
              className={activeControlTab === "sequencer" ? "tonnetz-controls-tab active" : "tonnetz-controls-tab"}
              role="tab"
              aria-selected={activeControlTab === "sequencer"}
              onClick={() => setActiveControlTab("sequencer")}
            >
              Sequencer
            </button>
          </div>

          <div className="tonnetz-controls-panels">
            {activeControlTab === "structure" && (
              <div className="tonnetz-controls-panel" role="tabpanel" aria-label="Structure controls">
                <div className="tonnetz-type-structure">
                  <div className="field">
                    <label htmlFor="tonnetz-tiling">Tiling</label>
                    <select
                      id="tonnetz-tiling"
                      value={tilingId ?? ""}
                      onChange={(event) => setTilingId(event.target.value)}
                      disabled={loadingOptions || tilingOptions.length === 0 || structureHasOwnGrid}
                    >
                      {tilingOptions.map((option) => (
                        <option key={option.id} value={option.id}>
                          {option.label}
                        </option>
                      ))}
                    </select>
                  </div>

                  <div className="field">
                    <label htmlFor="tonnetz-type">Tonnetz Type</label>
                    <select
                      id="tonnetz-type"
                      value={structureId ?? ""}
                      onChange={(event) => setStructureId(event.target.value)}
                      disabled={loadingOptions || structureOptions.length === 0}
                    >
                      {structureOptions.map((structure) => (
                        <option key={structure.id} value={structure.id}>
                          {structure.label}
                        </option>
                      ))}
                    </select>
                  </div>

                  <div className="field">
                    <label htmlFor="tonnetz-structure">Structure</label>
                    <select
                      id="tonnetz-structure"
                      value={intervalId ?? ""}
                      onChange={(event) => setIntervalId(event.target.value)}
                      disabled={loadingOptions || intervalOptions.length === 0}
                    >
                      {intervalOptions.map((interval) => (
                        <option key={interval.id} value={interval.id}>
                          {interval.label}
                        </option>
                      ))}
                    </select>
                  </div>
                </div>

                <div className="field">
                  <label htmlFor="tonnetz-level">Inflation Level</label>
                  <select
                    id="tonnetz-level"
                    value={level}
                    onChange={(event) => setLevel(Number(event.target.value))}
                    disabled={
                      loadingOptions ||
                      levelOptions.length === 0 ||
                      structureHasOwnGrid ||
                      !tilingHasLevels
                    }
                  >
                    {levelOptions.map((option) => (
                      <option key={option.value} value={option.value}>
                        {option.label}
                      </option>
                    ))}
                  </select>
                </div>

                <div className="field">
                  <label htmlFor="tonnetz-degree">Scale Degree</label>
                  <select
                    id="tonnetz-degree"
                    value={degree}
                    onChange={(event) => setDegree(event.target.value)}
                    disabled={loadingOptions}
                  >
                    {DEGREE_OPTIONS.map((option) => (
                      <option key={option} value={option}>
                        {option}
                      </option>
                    ))}
                  </select>
                </div>

                <div className="tonnetz-control-summary">
                  {!structureHasOwnGrid && (
                    <div>
                      <strong>Tiling:</strong> {activeTiling?.label ?? "—"}
                    </div>
                  )}
                  {!structureHasOwnGrid && tilingHasLevels && (
                    <div>
                      <strong>Level:</strong>{" "}
                      {levelOptions.find((candidate) => candidate.value === level)?.label ?? level}
                    </div>
                  )}
                  <div>
                    <strong>Structure:</strong> {activeStructure?.label ?? "—"}
                  </div>
                  {structureInterpretation && (
                    <div>
                      <strong>Interpretation:</strong> {structureInterpretation}
                    </div>
                  )}
                  <div>
                    <strong>Structure:</strong> {structureSummary}
                  </div>
                  <div>
                    <strong>Degree:</strong> {degree}
                  </div>
                </div>
              </div>
            )}
            {activeControlTab === "midi" && (
              <div className="tonnetz-controls-panel" role="tabpanel" aria-label="MIDI controls">
                <div className="field tonnetz-synth-toggle">
                  <label className="tonnetz-toggle">
                    <input
                      type="checkbox"
                      checked={synthEnabled}
                      onChange={(event) => setSynthEnabled(event.target.checked)}
                    />{" "}
                    Enable built-in synth
                  </label>
                </div>
                <div className="field tonnetz-synth-volume">
                  <label htmlFor="tonnetz-synth-volume">
                    Synth volume
                    <input
                      id="tonnetz-synth-volume"
                      type="range"
                      min={0}
                      max={127}
                      value={synthVolume}
                      onChange={(event) => {
                        const value = Number.parseInt(event.target.value, 10);
                        setSynthVolume(Number.isNaN(value) ? 0 : clampVelocity(value));
                      }}
                      disabled={!synthEnabled}
                    />
                    <span className="tonnetz-volume-value">{synthVolume}</span>
                  </label>
                </div>
                <div className="field tonnetz-synth-toggle">
                  <label className="tonnetz-toggle">
                    <input
                      type="checkbox"
                      checked={keyboardTriggerEnabled}
                      onChange={(event) => setKeyboardTriggerEnabled(event.target.checked)}
                    />{" "}
                    Use computer keyboard while holding a chord
                  </label>
                  <p className="tonnetz-field-help">
                    Hold the mouse on a chord, press A–; for individual notes, space for the full chord.
                  </p>
                </div>
                <div className="field">
                  <label htmlFor="tonnetz-external-output">External MIDI output</label>
                  <select
                    id="tonnetz-external-output"
                    value={selectedMixerOutput}
                    onChange={(event) => setSelectedMixerOutput(event.target.value)}
                  >
                    <option value={AUTO_MIXER_SELECTION}>Auto (prefer "MIDI Mixer")</option>
                    <option value={NO_MIXER_SELECTION}>None</option>
                    {availableMixerOutputs.map((name) => (
                      <option key={name} value={name}>
                        {name}
                      </option>
                    ))}
                  </select>
                </div>
                <div className="field">
                  <label htmlFor="tonnetz-midi-tuning">Tuning over MIDI</label>
                  <select
                    id="tonnetz-midi-tuning"
                    value={midiTuning}
                    onChange={(event) => setMidiTuning(event.target.value as TuningScheme)}
                  >
                    <option value="standard">Standard</option>
                    <option value="mpe">MPE</option>
                  </select>
                  <p className="tonnetz-field-help">
                    Standard bends the nearest note by up to 50 cents, in a bend range of 2
                    semitones. MPE sends one note per channel in a range of 48: choose it only
                    when the receiving synth is in MPE mode. This sets the external output and
                    the downloaded MIDI file; the built-in synth always uses Standard.
                  </p>
                </div>
                <div className="tonnetz-control-summary">
                  <div>
                    <strong>Synth:</strong> {synthStatusDescription}
                  </div>
                  <div>
                    <strong>External:</strong> {mixerStatusDescription}
                  </div>
                </div>
              </div>
            )}

            {activeControlTab === "render" && (
              <div className="tonnetz-controls-panel" role="tabpanel" aria-label="Render controls">
                <div className="field">
                  <label className="tonnetz-playback-select">
                    Quantization
                    <select
                      value={quantizationOption}
                      onChange={(event) =>
                        setQuantizationOption(event.target.value as PlaybackQuantizationOption | "none")
                      }
                      disabled={isRecording}
                    >
                      {QUANTIZATION_OPTIONS.map((option) => (
                        <option key={option.value} value={option.value}>
                          {option.label}
                        </option>
                      ))}
                    </select>
                  </label>
                </div>
                <div className="field tonnetz-meter-input">
                  <label>
                    Loop Meter
                    <div className="tonnetz-meter-fields">
                      <input
                        type="number"
                        min={1}
                        value={meterBeatsInput}
                        onChange={(event) => setMeterBeatsInput(event.target.value)}
                        disabled={isRecording}
                      />
                      <span>/</span>
                      <input
                        type="number"
                        min={1}
                        value={meterUnitInput}
                        onChange={(event) => setMeterUnitInput(event.target.value)}
                        disabled={isRecording}
                      />
                    </div>
                  </label>
                </div>
                <div className="field">
                  <label>
                    Tempo (BPM)
                    <input
                      type="number"
                      min={20}
                      max={400}
                      value={tempoBpm}
                      onChange={(event) => {
                        const value = Number.parseInt(event.target.value, 10);
                        if (Number.isNaN(value)) {
                          setTempoBpm(DEFAULT_TEMPO_BPM);
                          return;
                        }
                        const clamped = Math.min(400, Math.max(20, value));
                        setTempoBpm(clamped);
                      }}
                      disabled={isRecording}
                    />
                  </label>
                </div>
                <div className="tonnetz-render-actions">
                  <button
                    type="button"
                    onClick={handleRenderLoop}
                    disabled={isRecording || !hasRecordedSession || isRenderingPlayback}
                  >
                    Render Loop
                  </button>
                  <div className="tonnetz-render-status">
                    {isRenderingPlayback && <div className="status info">Rendering loop…</div>}
                    {playbackError && <div className="status error">{playbackError}</div>}
                    {renderedPlayback && !isRenderingPlayback && !playbackError && (
                      <div className="status info">
                        Loop ready: {renderedPlayback.events.length} chords ·{" "}
                        {renderedPlayback.totalSeconds.toFixed(2)} s ·{" "}
                        <a href={midiDownload?.href} download={midiDownload?.fileName}>
                          {midiDownload?.label}
                        </a>
                      </div>
                    )}
                  </div>
                </div>
              </div>
            )}

            {activeControlTab === "sequencer" && (
              <div className="tonnetz-controls-panel tonnetz-sequencer-controls" role="tabpanel" aria-label="Sequencer controls">
                <div className="tonnetz-sequencer-toprow">
                  <label className="tonnetz-toggle">
                    <input
                      type="checkbox"
                      checked={sequencerEnabled}
                      onChange={(event) =>
                        updateSequencerState((state) => ({
                          ...state,
                          enabled: event.target.checked
                        }))
                      }
                    />{" "}
                    Enable Tonnetz sequencer
                  </label>
                  <div className="field">
                    <label htmlFor="tonnetz-sequencer-operation">Set operation</label>
                    <select
                      id="tonnetz-sequencer-operation"
                      value={sequencerOperation}
                      onChange={(event) => setSequencerOperation(event.target.value as SequencerOperation)}
                      disabled={!sequencerEnabled}
                    >
                      {SEQUENCER_OPERATION_OPTIONS.map((option) => (
                        <option key={option.value} value={option.value}>
                          {option.label}
                        </option>
                      ))}
                    </select>
                  </div>
                </div>

                <div className="tonnetz-routing-matrix" aria-label="Sequencer routing matrix">
                  <table>
                    <thead>
                      <tr>
                        <th scope="col">Dim</th>
                        <th scope="col">Step</th>
                        <th scope="col">Gate</th>
                        <th scope="col">P1</th>
                        <th scope="col">P2</th>
                        <th scope="col">P3</th>
                        <th scope="col">P4</th>
                        <th scope="col">MIDI</th>
                        <th scope="col">Note</th>
                        <th scope="col">Chan</th>
                        <th scope="col">Vel</th>
                      </tr>
                    </thead>
                    <tbody>
                      {SEQUENCER_DIMENSIONS.map((dimension) => {
                        const route = sequencerState.midiRoutes[dimension];
                        const gateSpec = (sequencerState.gates ?? createDefaultSequencerGates())[dimension];
                        return (
                          <tr key={dimension}>
                            <th scope="row">{dimension}</th>
                            <td>
                              <select
                                aria-label={`Dimension ${dimension} duration`}
                                value={
                                  typeof sequencerState.durations[dimension] === "string"
                                    ? sequencerState.durations[dimension]
                                    : "quarter"
                                }
                                onChange={(event) =>
                                  handleSequencerDurationChange(dimension, event.target.value)
                                }
                              >
                                {SEQUENCER_DURATION_OPTIONS.map((option) => (
                                  <option key={option.value} value={option.value}>
                                    {option.label}
                                  </option>
                                ))}
	                              </select>
	                            </td>
	                            <td>
	                              <select
	                                aria-label={`Dimension ${dimension} gate`}
	                                value={typeof gateSpec === "string" ? gateSpec : "sixteenth"}
	                                onChange={(event) =>
	                                  handleSequencerGateChange(dimension, event.target.value)
	                                }
	                              >
	                                {SEQUENCER_DURATION_OPTIONS.map((option) => (
	                                  <option key={option.value} value={option.value}>
	                                    {option.label}
	                                  </option>
	                                ))}
	                              </select>
	                            </td>
	                            {[0, 1, 2, 3].map((slotIndex) => {
                              const sources = new Set(sequencerState.pitchRoute[slotIndex] ?? []);
                              return (
                                <td key={slotIndex}>
                                  <input
                                    type="checkbox"
                                    aria-label={`Route dimension ${dimension} to pitch ${slotIndex + 1}`}
                                    checked={sources.has(dimension)}
                                    onChange={(event) =>
                                      handleSequencerPitchRouteChange(
                                        slotIndex,
                                        dimension,
                                        event.target.checked
                                      )
                                    }
                                  />
                                </td>
                              );
                            })}
                            <td>
                              <input
                                type="checkbox"
                                aria-label={`Route dimension ${dimension} to MIDI`}
                                checked={route.enabled}
                                onChange={(event) =>
                                  handleSequencerMidiRouteChange(dimension, (current) => ({
                                    ...current,
                                    enabled: event.target.checked
                                  }))
                                }
                              />
                            </td>
                            <td>
                              <input
                                type="number"
                                min={0}
                                max={127}
                                value={route.note}
                                onChange={(event) => {
                                  const value = Number.parseInt(event.target.value, 10);
                                  handleSequencerMidiRouteChange(dimension, (current) => ({
                                    ...current,
                                    note: Number.isNaN(value) ? current.note : clampMidi(value)
                                  }));
                                }}
                              />
                            </td>
                            <td>
                              <input
                                type="number"
                                min={0}
                                max={15}
                                value={route.channel}
                                onChange={(event) => {
                                  const value = Number.parseInt(event.target.value, 10);
                                  handleSequencerMidiRouteChange(dimension, (current) => ({
                                    ...current,
                                    channel: Number.isNaN(value) ? current.channel : Math.max(0, Math.min(15, value))
                                  }));
                                }}
                              />
                            </td>
                            <td>
                              <input
                                type="number"
                                min={0}
                                max={127}
                                value={route.velocity}
                                onChange={(event) => {
                                  const value = Number.parseInt(event.target.value, 10);
                                  handleSequencerMidiRouteChange(dimension, (current) => ({
                                    ...current,
                                    velocity: Number.isNaN(value) ? current.velocity : clampVelocity(value)
                                  }));
                                }}
                              />
                            </td>
	                          </tr>
                        );
                      })}
                    </tbody>
                  </table>
                </div>

                <div className="tonnetz-sequencer-actions">
                  <button
                    type="button"
                    onClick={handleSequencerPlay}
                    disabled={!sequencerEnabled || isSequencerApplying || isSequencerPlaying || sequencerTotalBeats <= 0}
                  >
                    Play Sequencer
                  </button>
                  <button
                    type="button"
                    onClick={handleSequencerStop}
                    disabled={!isSequencerPlaying}
                  >
                    Stop
                  </button>
                  <button
                    type="button"
                    onClick={handleSequencerClear}
                    disabled={sequencerSelectedCount === 0 || isSequencerApplying}
                  >
                    Clear Sequencer
                  </button>
                </div>

                <div className="tonnetz-sequencer-status">
                  {isSequencerApplying && <div className="status info">Compiling sequencer…</div>}
                  {sequencerError && <div className="status error">{sequencerError}</div>}
                  <div>
                    {sequencerEnabled ? "Enabled" : "Disabled"} · {sequencerSelectedCount} vertices · {sequencerTotalBeats.toFixed(2)} beats ·{" "}
                    {sequencerPitchGateCount} pitch gates · {sequencerMidiEventCount} MIDI events
                  </div>
                  {isSequencerPlaying && (
                    <progress max={1} value={sequencerProgress} aria-label="Sequencer progress" />
                  )}
                </div>
              </div>
            )}
          </div>
        </div>
        <div className="tonnetz-transpose-section">
          <div
            className="tonnetz-controls-panel tonnetz-transpose-panel"
            role="region"
            aria-label="Transpose controls"
          >
            <div className="field tonnetz-transpose">
              <label htmlFor="tonnetz-transpose">Transpose (semitones)</label>
              <div className="tonnetz-transpose-controls">
                <button
                  type="button"
                  className="tonnetz-transpose-step"
                  onClick={() => setTransposeSemitones((value) => value - 1)}
                >
                  –
                </button>
                <input
                  id="tonnetz-transpose"
                  type="number"
                  step={1}
                  value={transposeSemitones}
                  onChange={(event) => {
                    const value = Number.parseInt(event.target.value, 10);
                    if (Number.isNaN(value)) {
                      setTransposeSemitones(0);
                      return;
                    }
                    setTransposeSemitones(value);
                  }}
                  aria-label="Transpose in semitones"
                />
                <button
                  type="button"
                  className="tonnetz-transpose-step"
                  onClick={() => setTransposeSemitones((value) => value + 1)}
                >
                  +
                </button>
                <button
                  type="button"
                  className="tonnetz-transpose-reset"
                  onClick={() => setTransposeSemitones(0)}
                >
                  Reset
                </button>
              </div>
            </div>
            <div className="tonnetz-control-summary">
              <strong>Current transpose:</strong>{" "}
              {transposeSemitones > 0 ? `+${transposeSemitones}` : transposeSemitones} st
            </div>
          </div>
        </div>
      </div>

      <div className="tonnetz-record-controls">
        <div className="tonnetz-record-section">
          <button
            type="button"
            className={isRecording ? "tonnetz-record-button active" : "tonnetz-record-button"}
            onClick={toggleRecording}
            disabled={synthEnabled && synthStatus !== "ready"}
          >
            {isRecording ? "Stop Recording" : "Record"}
          </button>
          <button type="button" onClick={clearRecorded} disabled={recordedChords.length === 0}>
            Clear Stack
          </button>
        </div>

        <div className="tonnetz-record-section tonnetz-status-section">
          <span className="tonnetz-synth-status">Synth: {synthStatusDescription}</span>
          <span className="tonnetz-mixer-status">External: {mixerStatusDescription}</span>
          {isRenderingPlayback && <div className="status info">Rendering loop…</div>}
          {playbackError && <div className="status error">{playbackError}</div>}
          {renderedPlayback && !isRenderingPlayback && !playbackError && (
            <div className="status info">
              Loop ready: {renderedPlayback.events.length} chords ·{" "}
              {renderedPlayback.totalSeconds.toFixed(2)} s ·{" "}
              <a href={midiDownload?.href} download={midiDownload?.fileName}>
                {midiDownload?.label}
              </a>{" "}
              · Use the Piano Roll tab to view and control the loop.
            </div>
          )}
        </div>
      </div>

      <div className="tonnetz-tab-bar" role="tablist">
        <button
          type="button"
          className={activeView === "tonnetz" ? "tonnetz-tab active" : "tonnetz-tab"}
          role="tab"
          aria-selected={activeView === "tonnetz"}
          onClick={() => setActiveView("tonnetz")}
        >
          Tonnetz
        </button>
        <button
          type="button"
          className={
            activeView === "piano-roll"
              ? "tonnetz-tab active"
              : hasRenderedPlayback
                ? "tonnetz-tab"
                : "tonnetz-tab disabled"
          }
          role="tab"
          aria-selected={activeView === "piano-roll"}
          aria-disabled={!hasRenderedPlayback}
          disabled={!hasRenderedPlayback}
          onClick={() => {
            if (hasRenderedPlayback) {
              setActiveView("piano-roll");
            }
          }}
        >
          Piano Roll
        </button>
      </div>

      <div className="tonnetz-tab-panels">
        {activeView === "tonnetz" && (
          <div className="tonnetz-panel" role="tabpanel">
            {optionsError && <div className="status error">{optionsError}</div>}
            {tilingError && <div className="status error">{tilingError}</div>}
            {sequencerError && <div className="status error">{sequencerError}</div>}
            {loadingTiling && <div className="status info">Loading tiling…</div>}
            <div className={sequencerEnabled ? "tonnetz-split-view" : "tonnetz-split-view tonnetz-split-view--single"}>
              <div className="tonnetz-column">
                <div className="tonnetz-column-header">Pitch Tonnetz</div>
                <div className="tonnetz-canvas" ref={containerRef} />
              </div>
              {sequencerEnabled && (
                <div className="tonnetz-column">
                  <div className="tonnetz-column-header">Sequencer Tonnetz</div>
                  <div className="tonnetz-canvas" ref={sequencerContainerRef} />
                </div>
              )}
            </div>
          </div>
        )}
        {activeView === "piano-roll" && (
          <div className="tonnetz-panel" role="tabpanel">
            {hasRenderedPlayback ? (
              <PianoRollView
                events={pianoRollEvents}
                totalSeconds={totalPlaybackSeconds}
                sourceTotalSeconds={renderedPlayback?.sourceTotalSeconds ?? totalPlaybackSeconds}
                progress={loopProgress}
                isPlaying={isLooping}
                onPlay={handleLoopPlay}
                onStop={handleLoopStop}
                midiDownloadHref={midiDownload?.href ?? null}
                beatGrid={renderedPlayback?.beatGrid ?? null}
                appliedTrimWindow={activeTrimWindow}
                pendingTrimWindow={pendingTrimWindow}
                onPendingTrimWindowChange={handlePendingTrimWindowChange}
                onApplyTrimWindow={handleApplyTrimWindow}
                onResetTrimWindow={handleResetTrimWindow}
                gridMode={gridOverlayMode}
                onGridModeChange={handleGridModeChange}
                snapToSubdivision={snapToSubdivision && Boolean(renderedPlayback?.beatGrid)}
                onSnapToSubdivisionChange={handleSnapToSubdivisionChange}
                isApplyingTrim={isRenderingPlayback}
              />
            ) : (
              <div className="status info">Render a loop to view the piano roll.</div>
            )}
          </div>
        )}
      </div>

      {activeView === "tonnetz" && currentChordDescription && (
        <div className="tonnetz-current">
          <h3>Current Chord</h3>
          <div className="tonnetz-current-name">
            {currentChordDescription.name ?? currentChordDescription.pitchClassNames.join(" ")}
          </div>
          {currentChordDescription.aliases.length > 0 && (
            <div className="tonnetz-current-aliases">
              Aliases: {currentChordDescription.aliases.join(", ")}
            </div>
          )}
          <div className="tonnetz-current-notes">
            Notes: {currentChordDescription.noteNames.join(", ")}
          </div>
          <div className="tonnetz-current-transpose">
            Transpose: {currentChordDescription.transpose > 0 ? `+${currentChordDescription.transpose}` : currentChordDescription.transpose} st
          </div>
        </div>
      )}

      {recordedChords.length > 0 && (
        <div className="tonnetz-recorded">
          <h3>Recorded Stack</h3>
          <ol>
            {recordedChords.map((entry) => (
              <li key={entry.id}>
                <span className="tonnetz-recorded-chord">
                  {entry.chordName ?? entry.pitchClassNames.join(" ")}
                </span>
                {entry.aliases.length > 0 && (
                  <span className="tonnetz-recorded-aliases">
                    Aliases: {entry.aliases.join(", ")}
                  </span>
                )}
                <span className="tonnetz-recorded-notes">{entry.noteNames.join(", ")}</span>
                <span className="tonnetz-recorded-transpose">
                  Transpose: {entry.transpose > 0 ? `+${entry.transpose}` : entry.transpose} st
                </span>
              </li>
            ))}
          </ol>
        </div>
      )}
    </div>
  );
}

export default TonnetzWidget;
