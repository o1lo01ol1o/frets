import { Fragment, useCallback, useEffect, useMemo, useRef, useState } from "react";
import TonnetzWidget, { type RecordedChord } from "./TonnetzWidget";
import MusicXmlExplorer from "./MusicXmlExplorer";
import FretboardOverlayDiagram, {
  DEFAULT_CHORD_COLOR,
  DEFAULT_SCALE_DIFF_OUTLINE_COLOR,
  DEFAULT_SCALE_DIFF_STROKE_WIDTH,
  type FretboardOverlaySet
} from "./FretboardOverlayDiagram";

type AnalysisPreset =
  | "MajorMinorTSD"
  | "MajorMinorDiatonic"
  | "ModalTSD"
  | "ModalDiatonic";

type HarmonicStepResponse = {
  index: number;
  tonality: number;
  key: string;
  weight: number;
  pitchClasses: number[];
  pitchClassNames: string[];
  scalePitchClasses?: number[];
  scalePitchClassNames?: string[];
  scaleDegreeLabels?: string[];
  scaleDeviationPitchClasses?: number[];
  scaleDeviationPitchClassNames?: string[];
  mode: string;
  function: string;
  degree: string;
  romanNumeral: string | null;
};

type AnalyzeResponse = {
  preset: string;
  steps: HarmonicStepResponse[];
};

type VoiceLeadingStringPosition = {
  string: number;
  fret: number;
  finger: string | null;
  pitchClass: string;
  pitchClassNumber: number;
  octave?: number | null;
  noteName?: string;
  label?: string | null;
};

type VoiceLeadingStep = {
  index: number;
  difficulty: number;
  transitionCost: number;
  pitchClasses: number[];
  pitchClassNames: string[];
  positions: VoiceLeadingStringPosition[];
};

type VoiceLeadingCandidate = {
  index: number;
  totalCost: number;
  steps: VoiceLeadingStep[];
};

type VoiceLeadingResponse = {
  totalCost?: number;
  steps: VoiceLeadingStep[];
  candidates?: VoiceLeadingCandidate[];
};

type OptimalTuningResponse = {
  tuning: { note: string; octave: number | null }[];
  frettings: VoiceLeadingStep[];
};

type ScaleNotesResponsePayload = {
  pitchClasses: number[];
  pitchClassNames: string[];
  diffPitchClasses?: number[];
  diffPitchClassNames?: string[];
};

type TuningOption = {
  id: string;
  label: string;
  strings: string[];
};

const PRESET_OPTIONS: Array<{ label: string; value: AnalysisPreset }> = [
  { label: "Major / Minor (Tonic-Subdominant-Dominant)", value: "MajorMinorTSD" },
  { label: "Major / Minor (Full diatonic)", value: "MajorMinorDiatonic" },
  { label: "Modal (T-S-D)", value: "ModalTSD" },
  { label: "Modal (Full diatonic)", value: "ModalDiatonic" }
];

const DEFAULT_GUITAR_TUNING = ["E2", "A2", "D3", "G3", "B3", "E4"] as const;

const GUITAR_STRING_OCTAVES = [2, 2, 3, 3, 3, 4] as const;
const BASS_STRING_OCTAVES = [1, 1, 2, 2] as const;
const MAX_VOICING_PATHS = 4;

const makeGuitarTuning = (notes: string[]): string[] =>
  notes.map((note, index) => `${note}${GUITAR_STRING_OCTAVES[index] ?? GUITAR_STRING_OCTAVES[GUITAR_STRING_OCTAVES.length - 1]}`);

const makeBassTuning = (notes: string[]): string[] =>
  notes.map((note, index) => `${note}${BASS_STRING_OCTAVES[index] ?? BASS_STRING_OCTAVES[BASS_STRING_OCTAVES.length - 1]}`);

const TUNING_OPTIONS: TuningOption[] = [
  {
    id: "guitar-standard",
    label: "Guitar – Standard (E A D G B E)",
    strings: [...DEFAULT_GUITAR_TUNING]
  },
  {
    id: "guitar-drop-d",
    label: "Guitar – Drop D (D A D G B E)",
    strings: makeGuitarTuning(["D", "A", "D", "G", "B", "E"])
  },
  {
    id: "guitar-double-harmonic-major",
    label: "Guitar – Double Harmonic Major (Bb A D G Bb D)",
    strings: makeGuitarTuning(["Bb", "A", "D", "G", "Bb", "D"])
  },
  {
    id: "guitar-drop-csharp",
    label: "Guitar – Drop C# (C# A D G B E)",
    strings: makeGuitarTuning(["Cs", "A", "D", "G", "B", "E"])
  },
  {
    id: "guitar-drop-c",
    label: "Guitar – Drop C (C G C F A D)",
    strings: makeGuitarTuning(["C", "G", "C", "F", "A", "D"])
  },
  {
    id: "guitar-drop-b",
    label: "Guitar – Drop B (B F# B E G# C#)",
    strings: makeGuitarTuning(["B", "Fs", "B", "E", "Gs", "Cs"])
  },
  {
    id: "guitar-drop-a",
    label: "Guitar – Drop A (A E A D F# B)",
    strings: makeGuitarTuning(["A", "E", "A", "D", "Fs", "B"])
  },
  {
    id: "guitar-dadgad",
    label: "Guitar – DADGAD (D A D G A D)",
    strings: makeGuitarTuning(["D", "A", "D", "G", "A", "D"])
  },
  {
    id: "guitar-half-step-down",
    label: "Guitar – Half Step Down (Eb Ab Db Gb Bb Eb)",
    strings: makeGuitarTuning(["Eb", "Gs", "Cs", "Fs", "Bb", "Eb"])
  },
  {
    id: "guitar-full-step-down",
    label: "Guitar – Full Step Down (D G C F A D)",
    strings: makeGuitarTuning(["D", "G", "C", "F", "A", "D"])
  },
  {
    id: "guitar-half-step-up",
    label: "Guitar – Half Step Up (F Bb Eb G# C F)",
    strings: makeGuitarTuning(["F", "Bb", "Eb", "Gs", "C", "F"])
  },
  {
    id: "guitar-open-c",
    label: "Guitar – Open C (C G C G C E)",
    strings: makeGuitarTuning(["C", "G", "C", "G", "C", "E"])
  },
  {
    id: "guitar-open-d",
    label: "Guitar – Open D (D A D F# A D)",
    strings: makeGuitarTuning(["D", "A", "D", "Fs", "A", "D"])
  },
  {
    id: "guitar-open-e",
    label: "Guitar – Open E (E B E G# B E)",
    strings: makeGuitarTuning(["E", "B", "E", "Gs", "B", "E"])
  },
  {
    id: "guitar-open-f",
    label: "Guitar – Open F (F A C F C F)",
    strings: makeGuitarTuning(["F", "A", "C", "F", "C", "F"])
  },
  {
    id: "guitar-open-g",
    label: "Guitar – Open G (D G D G B D)",
    strings: makeGuitarTuning(["D", "G", "D", "G", "B", "D"])
  },
  {
    id: "guitar-open-a",
    label: "Guitar – Open A (E A E A C# E)",
    strings: makeGuitarTuning(["E", "A", "E", "A", "Cs", "E"])
  },
  {
    id: "bass-standard-4",
    label: "Bass – Standard 4-String (E A D G)",
    strings: makeBassTuning(["E", "A", "D", "G"])
  },
  {
    id: "bass-drop-d",
    label: "Bass – Drop D (D A D G)",
    strings: makeBassTuning(["D", "A", "D", "G"])
  }
];

const DEFAULT_TUNING_ID = "guitar-standard";

const defaultServer = (() => {
  if (typeof window === "undefined") {
    return "http://localhost:8081";
  }
  const { protocol, hostname } = window.location;
  if (protocol === "http:" || protocol === "https:") {
    const resolvedHost = hostname && hostname.trim().length > 0 ? hostname : "localhost";
    const scheme = protocol === "https:" ? "https" : "http";
    return `${scheme}://${resolvedHost}:8081`;
  }
  return "http://localhost:8081";
})();

const normalisePitchClass = (value: number): number => ((value % 12) + 12) % 12;

const normaliseUrl = (raw: string): string => raw.replace(/\/+$/, "");

const CHROMATIC_NAMES: readonly string[] = [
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

const ENHARMONIC_LABELS: readonly string[][] = [
  ["C", "B#"],
  ["Db", "Cs"],
  ["D"],
  ["Eb", "Ds"],
  ["E", "Fb"],
  ["F", "E#"],
  ["Gb", "Fs"],
  ["G"],
  ["Ab", "Gs"],
  ["A"],
  ["Bb", "As"],
  ["B", "Cb"]
] as const;

const MODE_INTERVALS: Record<string, number[]> = {
  Ionian: [0, 2, 4, 5, 7, 9, 11],
  Major: [0, 2, 4, 5, 7, 9, 11],
  Dorian: [0, 2, 3, 5, 7, 9, 10],
  Phrygian: [0, 1, 3, 5, 7, 8, 10],
  Lydian: [0, 2, 4, 6, 7, 9, 11],
  Mixolydian: [0, 2, 4, 5, 7, 9, 10],
  Aeolian: [0, 2, 3, 5, 7, 8, 10],
  Minor: [0, 2, 3, 5, 7, 8, 10],
  Locrian: [0, 1, 3, 5, 6, 8, 10]
};

const MODE_DEGREE_LABELS: Record<string, readonly string[]> = {
  Ionian: ["1", "2", "3", "4", "5", "6", "7"],
  Major: ["1", "2", "3", "4", "5", "6", "7"],
  Dorian: ["1", "2", "min3", "4", "5", "6", "min7"],
  Phrygian: ["1", "min2", "min3", "4", "5", "min6", "min7"],
  Lydian: ["1", "2", "3", "aug4", "5", "6", "7"],
  Mixolydian: ["1", "2", "3", "4", "5", "6", "min7"],
  Aeolian: ["1", "2", "min3", "4", "5", "min6", "min7"],
  Minor: ["1", "2", "min3", "4", "5", "min6", "min7"],
  Locrian: ["1", "min2", "min3", "4", "dim5", "min6", "min7"]
};

const resolveModeKey = (modeName?: string | null): string | null => {
  if (!modeName) {
    return null;
  }
  const trimmed = modeName.trim();
  if (trimmed.length === 0) {
    return null;
  }
  const normalized = trimmed.replace(/\s+/g, "");
  if (MODE_INTERVALS[trimmed]) {
    return trimmed;
  }
  if (MODE_INTERVALS[normalized]) {
    return normalized;
  }
  const canonical =
    normalized.charAt(0).toUpperCase() + normalized.slice(1).toLowerCase();
  return MODE_INTERVALS[canonical] ? canonical : null;
};

const getModeDegreeLabels = (modeKey: string, length: number): string[] => {
  const normalized = resolveModeKey(modeKey) ?? modeKey;
  const explicit = MODE_DEGREE_LABELS[normalized];
  if (explicit && explicit.length >= length) {
    return explicit.slice(0, length);
  }

  const majorDegrees = ["1", "2", "3", "4", "5", "6", "7"];
  const intervals = MODE_INTERVALS[normalized] ?? MODE_INTERVALS.Ionian;
  const majorIntervals = MODE_INTERVALS.Ionian;

  return intervals.slice(0, length).map((interval, idx) => {
    const base = majorDegrees[idx] ?? `${idx + 1}`;
    const diff = interval - (majorIntervals[idx] ?? interval);
    if (diff === -1) {
      if (base === "3" || base === "6" || base === "7") {
        return `min${base}`;
      }
      return `♭${base}`;
    }
    if (diff === 1) {
      if (base === "4") {
        return `aug${base}`;
      }
      return `♯${base}`;
    }
    return base;
  });
};

const formatPitchClassLabel = (pitchClass: number): string => {
  const entries = ENHARMONIC_LABELS[normalisePitchClass(pitchClass)];
  if (entries && entries.length > 0) {
    return entries.join(",");
  }
  const fallback = CHROMATIC_NAMES[normalisePitchClass(pitchClass)];
  return fallback ?? String(pitchClass);
};

const splitPitchAndOctave = (token: string): { pitch: string; octave?: number } => {
  const trimmed = token.trim();
  if (!trimmed) {
    return { pitch: trimmed };
  }
  const match = trimmed.match(/^([A-Ga-g])([#sSbB]?)(-?\d+)?$/);
  if (match) {
    const letter = match[1]!.toUpperCase();
    const accidentalRaw = match[2] ?? "";
    const accidental = accidentalRaw
      .replace(/s/gi, "#")
      .replace(/b/gi, "b")
      .toUpperCase();
    const pitch = `${letter}${accidental}`.toUpperCase();
    const octave = match[3] ? Number.parseInt(match[3]!, 10) : undefined;
    return { pitch, octave: Number.isNaN(octave) ? undefined : octave };
  }
  return { pitch: trimmed.toUpperCase() };
};

const serializeTuningValue = (entry: string): string | number | { pitch: string; octave?: number } => {
  const { pitch, octave } = splitPitchAndOctave(entry);
  if (octave !== undefined) {
    return { pitch, octave };
  }
  return { pitch };
};

type AsyncState = "idle" | "loading" | "success" | "error";

function App() {
  const [serverUrl, setServerUrl] = useState<string>(defaultServer);
  const [preset, setPreset] = useState<AnalysisPreset>("ModalDiatonic");
  const [recordedChords, setRecordedChords] = useState<RecordedChord[]>([]);
  const [progression, setProgression] = useState<number[][]>([]);
  const [isRecording, setIsRecording] = useState(false);

  const [analysis, setAnalysis] = useState<AnalyzeResponse | null>(null);
  const [analysisState, setAnalysisState] = useState<AsyncState>("idle");
  const [analysisError, setAnalysisError] = useState<string | null>(null);

  const [selectedTuningId, setSelectedTuningId] = useState<string>(DEFAULT_TUNING_ID);
  const selectedTuning = useMemo<TuningOption>(() => {
    return TUNING_OPTIONS.find((option) => option.id === selectedTuningId) ?? TUNING_OPTIONS[0];
  }, [selectedTuningId]);

  const [voiceLeading, setVoiceLeading] = useState<VoiceLeadingResponse | null>(null);
  const [voiceState, setVoiceState] = useState<AsyncState>("idle");
  const [voiceError, setVoiceError] = useState<string | null>(null);
  const [selectedVoicingIndex, setSelectedVoicingIndex] = useState<number>(0);
  const [activeLoopIndex, setActiveLoopIndex] = useState<number | null>(null);

  const [tuningMode, setTuningMode] = useState<"standard" | "optimal">("standard");
  const [optimalTuningData, setOptimalTuningData] = useState<OptimalTuningResponse | null>(null);
  const [optimalState, setOptimalState] = useState<AsyncState>("idle");
  const [optimalError, setOptimalError] = useState<string | null>(null);
  const [stackWeightInput, setStackWeightInput] = useState<string>("1");
  const [scaleWeightInput, setScaleWeightInput] = useState<string>("0");
  const [chordColorModes, setChordColorModes] = useState<Record<number, "positions" | "chromatic">>({});
  const [scaleRenderMode, setScaleRenderMode] = useState<"analyzed" | "custom">("analyzed");
  const [customScaleMode, setCustomScaleMode] = useState<string>("Ionian");
  const [customScaleTonic, setCustomScaleTonic] = useState<number>(0);
  const [customScaleTransposeInput, setCustomScaleTransposeInput] = useState<string>("0");
  const [inputSource, setInputSource] = useState<"tonnetz" | "musicxml">("tonnetz");

  const scaleCacheRef = useRef<Map<string, ScaleNotesResponsePayload>>(new Map());
  const [, forceScaleCacheUpdate] = useState(0);

  const analysisAbortRef = useRef<AbortController | null>(null);
  const voiceAbortRef = useRef<AbortController | null>(null);
  const optimalAbortRef = useRef<AbortController | null>(null);

  const handleRecordedStack = useCallback(
    ({
      chords,
      progression: recordedProgression
    }: {
      chords: RecordedChord[];
      progression: number[][];
      baseProgression?: number[][];
    }) => {
      setRecordedChords(chords);
      setProgression(recordedProgression);
    },
    []
  );

  useEffect(() => {
    return () => {
      analysisAbortRef.current?.abort();
      voiceAbortRef.current?.abort();
    };
  }, []);

  const progressionSignature = useMemo(() => JSON.stringify(progression), [progression]);
  const tuningSignature = useMemo(() => JSON.stringify(selectedTuning.strings), [selectedTuning]);
  const normalizedWeights = useMemo(() => {
    const stackRaw = Number.parseFloat(stackWeightInput);
    const scaleRaw = Number.parseFloat(scaleWeightInput);
    const stack = Number.isFinite(stackRaw) ? Math.max(0, stackRaw) : 0;
    const scale = Number.isFinite(scaleRaw) ? Math.max(0, scaleRaw) : 0;
    const total = stack + scale;
    if (total > 0) {
      return {
        stack: stack / total,
        scale: scale / total
      };
    }
    return { stack: 1, scale: 0 };
  }, [stackWeightInput, scaleWeightInput]);

  const analysisSteps = useMemo(() => {
    if (!analysis?.steps) {
      return [];
    }
    return [...analysis.steps].sort((left, right) => left.index - right.index);
  }, [analysis]);

  const voiceLeadingCandidates = useMemo<VoiceLeadingCandidate[]>(() => {
    if (!voiceLeading) {
      return [];
    }
    if (Array.isArray(voiceLeading.candidates) && voiceLeading.candidates.length > 0) {
      return voiceLeading.candidates
        .map((candidate) => ({
          index: candidate.index,
          totalCost: candidate.totalCost,
          steps: [...candidate.steps].sort((left, right) => left.index - right.index)
        }))
        .sort((left, right) => left.index - right.index);
    }
    if (Array.isArray(voiceLeading.steps) && voiceLeading.steps.length > 0) {
      return [
        {
          index: 0,
          totalCost: voiceLeading.totalCost ?? 0,
          steps: [...voiceLeading.steps].sort((left, right) => left.index - right.index)
        }
      ];
    }
    return [];
  }, [voiceLeading]);

  const activeVoiceLeading = useMemo<VoiceLeadingCandidate | null>(() => {
    if (voiceLeadingCandidates.length === 0) {
      return null;
    }
    const match = voiceLeadingCandidates.find((candidate) => candidate.index === selectedVoicingIndex);
    return match ?? voiceLeadingCandidates[0] ?? null;
  }, [selectedVoicingIndex, voiceLeadingCandidates]);

  useEffect(() => {
    if (voiceLeadingCandidates.length === 0) {
      if (selectedVoicingIndex !== 0) {
        setSelectedVoicingIndex(0);
      }
      return;
    }
    const hasCandidate = voiceLeadingCandidates.some((candidate) => candidate.index === selectedVoicingIndex);
    if (!hasCandidate) {
      setSelectedVoicingIndex(voiceLeadingCandidates[0]!.index);
    }
  }, [voiceLeadingCandidates, selectedVoicingIndex]);

  const voiceLeadingSteps = useMemo(() => {
    if (!activeVoiceLeading) {
      return [];
    }
    return activeVoiceLeading.steps;
  }, [activeVoiceLeading]);

  useEffect(() => {
    if (isRecording) {
      return;
    }
    const trimmedServer = serverUrl.trim();
    if (progression.length === 0) {
      analysisAbortRef.current?.abort();
      setAnalysis(null);
      setAnalysisState("idle");
      setAnalysisError(null);
      return;
    }
    if (!trimmedServer) {
      setAnalysis(null);
      setAnalysisState("error");
      setAnalysisError("Server URL is required to analyze the recorded stack.");
      return;
    }
    const controller = new AbortController();
    analysisAbortRef.current?.abort();
    analysisAbortRef.current = controller;
    setAnalysisState("loading");
    setAnalysisError(null);
    const endpoint = `${normaliseUrl(trimmedServer)}/analyze`;
    fetch(endpoint, {
      method: "POST",
      headers: {
        "Content-Type": "application/json"
      },
      body: JSON.stringify({
        preset,
        progression
      }),
      signal: controller.signal
    })
      .then(async (response) => {
        if (!response.ok) {
          const detail = await response.json().catch(() => ({}));
          const message =
            (detail && typeof detail.error === "string" && detail.error) ||
            `${response.status} ${response.statusText}`;
          throw new Error(message);
        }
        return (await response.json()) as AnalyzeResponse;
      })
      .then((data) => {
        setAnalysis(data);
        setAnalysisState("success");
      })
      .catch((error) => {
        if (controller.signal.aborted) {
          return;
        }
        setAnalysis(null);
        setAnalysisState("error");
        setAnalysisError(error instanceof Error ? error.message : "Unable to analyze progression.");
      });
    return () => controller.abort();
  }, [progressionSignature, preset, serverUrl, isRecording]);

  useEffect(() => {
    if (isRecording) {
      return;
    }
    const trimmedServer = serverUrl.trim();
    if (progression.length === 0) {
      voiceAbortRef.current?.abort();
      setVoiceLeading(null);
      setVoiceState("idle");
      setVoiceError(null);
      return;
    }
    if (!trimmedServer) {
      setVoiceLeading(null);
      setVoiceState("error");
      setVoiceError("Server URL is required to compute voice-leading.");
      return;
    }
    const controller = new AbortController();
    voiceAbortRef.current?.abort();
    voiceAbortRef.current = controller;
    setVoiceState("loading");
    setVoiceError(null);
    const endpoint = `${normaliseUrl(trimmedServer)}/voice-leading`;
    const serializedTuning = selectedTuning.strings.map(serializeTuningValue);
    fetch(endpoint, {
      method: "POST",
      headers: {
        "Content-Type": "application/json"
      },
      body: JSON.stringify({
        tuning: serializedTuning,
        progression,
        maxCandidates: 12,
        maxPaths: MAX_VOICING_PATHS
      }),
      signal: controller.signal
    })
      .then(async (response) => {
        if (!response.ok) {
          const detail = await response.json().catch(() => ({}));
          const message =
            (detail && typeof detail.error === "string" && detail.error) ||
            `${response.status} ${response.statusText}`;
          throw new Error(message);
        }
        return (await response.json()) as VoiceLeadingResponse;
      })
      .then((data) => {
        setVoiceLeading(data);
        setVoiceState("success");
      })
      .catch((error) => {
        if (controller.signal.aborted) {
          return;
        }
        setVoiceLeading(null);
        setVoiceState("error");
        setVoiceError(error instanceof Error ? error.message : "Unable to compute voice-leading.");
      });
    return () => controller.abort();
  }, [progressionSignature, tuningSignature, serverUrl, isRecording, selectedTuning]);

  useEffect(() => {
    if (isRecording || tuningMode !== "optimal") {
      return;
    }
    const trimmedServer = serverUrl.trim();
    if (progression.length === 0) {
      optimalAbortRef.current?.abort();
      setOptimalTuningData(null);
      setOptimalState("idle");
      setOptimalError(null);
      return;
    }
    if (!trimmedServer) {
      setOptimalTuningData(null);
      setOptimalState("error");
      setOptimalError("Server URL is required to compute optimal tuning.");
      return;
    }

    const controller = new AbortController();
    optimalAbortRef.current?.abort();
    optimalAbortRef.current = controller;
    setOptimalState("loading");
    setOptimalError(null);

    const endpoint = `${normaliseUrl(trimmedServer)}/fretboard/optimal-tuning`;
    // Map existing tuning format to what the server expects for baseTuning
    const baseTuning = selectedTuning.strings.map((s) => {
      const { pitch, octave } = splitPitchAndOctave(s);
      return { note: pitch, octave };
    });

    fetch(endpoint, {
      method: "POST",
      headers: {
        "Content-Type": "application/json"
      },
      body: JSON.stringify({
        preset,
        progression,
        baseTuning,
        k: 12,
        stackWeight: normalizedWeights.stack,
        scaleWeight: normalizedWeights.scale
      }),
      signal: controller.signal
    })
      .then(async (response) => {
        if (!response.ok) {
          const detail = await response.json().catch(() => ({}));
          const message =
            (detail && typeof detail.error === "string" && detail.error) ||
            `${response.status} ${response.statusText}`;
          throw new Error(message);
        }
        return (await response.json()) as OptimalTuningResponse;
      })
      .then((data) => {
        setOptimalTuningData(data);
        setOptimalState("success");
      })
      .catch((error) => {
        if (controller.signal.aborted) {
          return;
        }
        setOptimalTuningData(null);
        setOptimalState("error");
        setOptimalError(error instanceof Error ? error.message : "Unable to compute optimal tuning.");
      });

    return () => controller.abort();
  }, [
    tuningMode,
    progressionSignature,
    tuningSignature, // If base tuning changes, we might want to re-optimize
    serverUrl,
    isRecording,
    preset,
    selectedTuning,
    normalizedWeights.stack,
    normalizedWeights.scale
  ]);

  useEffect(() => {
    if (isRecording) {
      return;
    }
    if (analysisSteps.length === 0) {
      return;
    }
    const trimmedServer = serverUrl.trim();
    if (!trimmedServer) {
      return;
    }
    const pending: Array<{ key: string; mode: string; tonic: number }> = [];
    analysisSteps.forEach((step) => {
      const mode = step.mode;
      const tonic = step.tonality;
      if (typeof mode !== "string" || mode.trim().length === 0) {
        return;
      }
      if (typeof tonic !== "number") {
        return;
      }
      const key = `${mode}:${tonic}`;
      if (!scaleCacheRef.current.has(key)) {
        pending.push({ key, mode, tonic });
      }
    });
    if (pending.length === 0) {
      return;
    }
    const controller = new AbortController();
    (async () => {
      try {
        const results = await Promise.all(
          pending.map((request) =>
            fetchScaleNotes(trimmedServer, request.mode, request.tonic, controller.signal)
          )
        );
        let updated = false;
        results.forEach((payload, index) => {
          const request = pending[index];
          if (request && !scaleCacheRef.current.has(request.key)) {
            scaleCacheRef.current.set(request.key, payload);
            updated = true;
          }
        });
        if (updated) {
          forceScaleCacheUpdate((value) => value + 1);
        }
      } catch (error) {
        if (!controller.signal.aborted) {
          console.error("Failed to fetch scale overlays", error);
        }
      }
    })();
    return () => controller.abort();
  }, [analysisSteps, serverUrl, isRecording, forceScaleCacheUpdate]);

  const combinedRows = useMemo(() => {
    const frettings =
      tuningMode === "optimal" ? optimalTuningData?.frettings ?? [] : voiceLeadingSteps;

    const length = Math.max(
      progression.length,
      analysisSteps.length,
      frettings.length,
      recordedChords.length
    );
  return Array.from({ length }, (_, index) => ({
      analysis: analysisSteps[index] ?? null,
      voice: frettings[index] ?? null,
      recorded: recordedChords[index] ?? null,
      pitchClasses: progression[index] ?? [],
      chordColorMode: chordColorModes[index] ?? "positions"
    }));
  }, [
    analysisSteps,
    voiceLeadingSteps,
    progression,
    recordedChords,
    tuningMode,
    optimalTuningData,
    chordColorModes,
    scaleRenderMode,
    customScaleMode,
    customScaleTonic,
    customScaleTransposeInput
  ]);

  const showResults = progression.length > 0 && !isRecording;

  const currentTuning = useMemo(() => {
    if (tuningMode === "optimal" && optimalTuningData) {
      return optimalTuningData.tuning.map((t) => `${t.note}${t.octave ?? 2}`);
    }
    return selectedTuning.strings;
  }, [tuningMode, optimalTuningData, selectedTuning]);

  const showVoicingSelector = tuningMode === "standard" && voiceLeadingCandidates.length > 1;

  return (
    <div className="integrated-app">
      <header className="integrated-header">
        <div className="integrated-title">
          <h1>Harmonic Lab Console</h1>
          <p>Record Tonnetz gestures, inspect harmonic function, and visualise frettings in one view.</p>
          <div className="integrated-lab-links" aria-label="Epiplexity listening experiments">
            <a className="integrated-rhythm-link" href="/rhythm-blends">
              Explore six playable rhythm blends
            </a>
            <a className="integrated-rhythm-link" href="/epiplexity">
              Explore eight functional-harmony blends
            </a>
            <a className="integrated-rhythm-link" href="/epiplexity/structural">
              Hear structure-first modulation
            </a>
            <a className="integrated-rhythm-link" href="/epiplexity/ten-chord-bo">
              Compare ten-chord BO with random
            </a>
            <a className="integrated-rhythm-link" href="/epiplexity/bach-cem">
              Hear full-source Bach island CEM continuations
            </a>
            <a className="integrated-rhythm-link" href="/epiplexity/bach-generations">
              Hear all recent Bach generations
            </a>
            <a className="integrated-rhythm-link" href="/epiplexity/bach-direct-generations">
              Hear the 23 direct-CNN Bach generations
            </a>
          </div>
        </div>
        <div className="integrated-controls">
          <label className="integrated-control">
            <span>Server URL</span>
            <input
              type="url"
              value={serverUrl}
              onChange={(event) => setServerUrl(event.target.value)}
              placeholder="http://localhost:8081"
              spellCheck={false}
            />
          </label>
          {inputSource === "tonnetz" && (
            <>
              <label className="integrated-control">
                <span>Analysis Preset</span>
                <select value={preset} onChange={(event) => setPreset(event.target.value as AnalysisPreset)}>
                  {PRESET_OPTIONS.map((option) => (
                    <option key={option.value} value={option.value}>
                      {option.label}
                    </option>
                  ))}
                </select>
              </label>
              <label className="integrated-control">
                <span>Instrument Tuning</span>
                <select value={selectedTuningId} onChange={(event) => setSelectedTuningId(event.target.value)}>
                  {TUNING_OPTIONS.map((option) => (
                    <option key={option.id} value={option.id}>
                      {option.label}
                    </option>
                  ))}
                </select>
              </label>
              <div className="integrated-control integrated-control--toggle">
                <span>Mode</span>
                <div className="toggle-group">
                  <button
                    type="button"
                    className={tuningMode === "standard" ? "active" : ""}
                    onClick={() => setTuningMode("standard")}
                  >
                    Standard
                  </button>
                  <button
                    type="button"
                    className={tuningMode === "optimal" ? "active" : ""}
                    onClick={() => setTuningMode("optimal")}
                  >
                    Optimal
                  </button>
                </div>
              </div>
              <label className="integrated-control">
                <span>Scale Display</span>
                <select
                  value={scaleRenderMode}
                  onChange={(event) => setScaleRenderMode(event.target.value as "analyzed" | "custom")}
                >
                  <option value="analyzed">Analyzed Scale</option>
                  <option value="custom">Custom Scale</option>
                </select>
              </label>
            </>
          )}
          {inputSource === "tonnetz" && scaleRenderMode === "custom" && (
            <div className="integrated-control integrated-control--scale">
              <span>Custom Scale Settings</span>
              <div className="scale-inputs">
                <label>
                  Mode
                  <select
                    value={customScaleMode}
                    onChange={(event) => setCustomScaleMode(event.target.value)}
                  >
                    {Object.keys(MODE_INTERVALS).map((modeKey) => (
                      <option key={modeKey} value={modeKey}>
                        {modeKey}
                      </option>
                    ))}
                  </select>
                </label>
                <label>
                  Tonic
                  <select
                    value={customScaleTonic}
                    onChange={(event) =>
                      setCustomScaleTonic(Number.parseInt(event.target.value, 10) || 0)
                    }
                  >
                    {CHROMATIC_NAMES.map((_, index) => {
                      const label = formatPitchClassLabel(index);
                      return (
                        <option key={`tonic-${index}`} value={index}>
                          {label}
                        </option>
                      );
                    })}
                  </select>
                </label>
                <label>
                  Transpose
                  <input
                    type="number"
                    step="1"
                    value={customScaleTransposeInput}
                    onChange={(event) => setCustomScaleTransposeInput(event.target.value)}
                    inputMode="numeric"
                  />
                </label>
              </div>
            </div>
          )}
          {inputSource === "tonnetz" && tuningMode === "optimal" && (
            <div className="integrated-control integrated-control--weights">
              <span>Optimal Tuning Weights</span>
              <div className="weight-inputs">
                <label>
                  Stack
                  <input
                    type="number"
                    min={0}
                    step="0.1"
                    value={stackWeightInput}
                    onChange={(event) => setStackWeightInput(event.target.value)}
                    inputMode="decimal"
                  />
                </label>
                <label>
                  Scale
                  <input
                    type="number"
                    min={0}
                    step="0.1"
                    value={scaleWeightInput}
                    onChange={(event) => setScaleWeightInput(event.target.value)}
                    inputMode="decimal"
                  />
                </label>
              </div>
              <small>
                Normalized: {normalizedWeights.stack.toFixed(2)} / {normalizedWeights.scale.toFixed(2)}
              </small>
            </div>
          )}
        </div>
      </header>
      <div className="input-source-tabs">
        <button
          type="button"
          className={inputSource === "tonnetz" ? "tab-button active" : "tab-button"}
          onClick={() => setInputSource("tonnetz")}
        >
          Tonnetz &amp; Manual
        </button>
        <button
          type="button"
          className={inputSource === "musicxml" ? "tab-button active" : "tab-button"}
          onClick={() => setInputSource("musicxml")}
        >
          MusicXML Query
        </button>
      </div>
      {inputSource === "musicxml" ? (
        <MusicXmlExplorer serverUrl={serverUrl} onServerUrlChange={setServerUrl} />
      ) : (
        <div className="integrated-body">
        <section className="integrated-column integrated-column--left">
          <TonnetzWidget
            serverUrl={serverUrl}
            onRecordedStack={handleRecordedStack}
            onRecordingStateChange={setIsRecording}
            onLoopEvent={({ index, active }) => {
              setActiveLoopIndex((current) => (active ? index : current === index ? null : current));
            }}
          />
          {!isRecording && progression.length > 0 && (
            <div className="integrated-stack-summary">
              <h3>Recorded Stack</h3>
              <div className="stack-details">
                <div>
                  <strong>Chord count:</strong> {recordedChords.length}
                </div>
                <div>
                  <strong>Most recent:</strong>{" "}
                  {recordedChords.length > 0
                    ? (recordedChords[recordedChords.length - 1]?.noteNames ?? []).join(", ") ||
                    (recordedChords[recordedChords.length - 1]?.pitchClassNames ?? []).join(" ")
                    : "—"}
                </div>
              </div>
            </div>
          )}
        </section>
        {showResults && (
          <section className="integrated-column integrated-column--right">
            <div className="results-header">
              <div>
                <h2>Recorded Progression</h2>
                <p>Harmonic context and instrument layouts for each captured chord.</p>
              </div>
              <div className="results-meta">
                <span>{currentTuning.join(" • ")}</span>
                {showVoicingSelector && (
                  <label className="voicing-selector" htmlFor="voicing-set">
                    <span>Voicing Set</span>
                    <select
                      id="voicing-set"
                      value={selectedVoicingIndex}
                      onChange={(event) => {
                        const next = Number.parseInt(event.target.value, 10);
                        setSelectedVoicingIndex(Number.isNaN(next) ? 0 : next);
                      }}
                    >
                      {voiceLeadingCandidates.map((candidate, optionIdx) => (
                        <option key={candidate.index} value={candidate.index}>
                          {`Option ${optionIdx + 1} — cost ${candidate.totalCost}`}
                        </option>
                      ))}
                    </select>
                  </label>
                )}
              </div>
            </div>
            {analysisState === "loading" && <div className="status info">Analyzing recorded stack…</div>}
            {analysisState === "error" && analysisError && <div className="status error">{analysisError}</div>}

            {tuningMode === "standard" && voiceState === "loading" && (
              <div className="status info">Computing voice-leading layouts…</div>
            )}
            {tuningMode === "standard" && voiceState === "error" && voiceError && (
              <div className="status error">{voiceError}</div>
            )}

            {tuningMode === "optimal" && optimalState === "loading" && (
              <div className="status info">Computing optimal tuning…</div>
            )}
            {tuningMode === "optimal" && optimalState === "error" && optimalError && (
              <div className="status error">{optimalError}</div>
            )}

            <div className="progression-grid">
              {combinedRows.map((row, index) => {
                const analysisStep = row.analysis;
                const voiceStep = row.voice;
                const recorded = row.recorded;
                const chordColorMode = row.chordColorMode ?? "positions";
                const chordLabel =
                  analysisStep?.pitchClassNames?.join(" ") ||
                  recorded?.noteNames?.join(", ") ||
                  recorded?.pitchClassNames?.join(" ") ||
                  row.pitchClasses.map((pc) => formatPitchClassLabel(pc)).join(" ");

                const overlays: FretboardOverlaySet[] = [];

                let scalePitchClasses: number[] = [];
                let scalePitchClassNames: string[] = [];
                let degreeLabels: string[] = [];
                let scaleLabel: string | undefined;
                let scaleRootName: string | undefined;
                let scaleDeviationPitchClasses: number[] = [];
                let scaleDeviationNames: string[] = [];

                if (scaleRenderMode === "custom") {
                  const resolvedModeKey =
                    resolveModeKey(customScaleMode) ?? customScaleMode ?? "Ionian";
                  const transposeValue = Number.parseInt(customScaleTransposeInput, 10);
                  const transpose = Number.isFinite(transposeValue) ? transposeValue : 0;
                  const tonicPitchClass = normalisePitchClass(customScaleTonic + transpose);
                  const intervals = MODE_INTERVALS[resolvedModeKey] ?? MODE_INTERVALS.Ionian;
                  scalePitchClasses = Array.from(
                    new Set(
                      intervals.map((interval) => normalisePitchClass(tonicPitchClass + interval))
                    )
                  );
                  scalePitchClassNames = scalePitchClasses.map((pc) => formatPitchClassLabel(pc));
                  scaleRootName = formatPitchClassLabel(tonicPitchClass);
                  scaleLabel = `${scaleRootName ?? "Scale"} ${resolvedModeKey}`;
                  degreeLabels = getModeDegreeLabels(resolvedModeKey, scalePitchClasses.length);
                  scaleDeviationPitchClasses = [];
                  scaleDeviationNames = [];
                } else if (analysisStep) {
                  const modeName = analysisStep.mode;
                  const tonicValue = analysisStep.tonality;
                  const resolvedModeKey = resolveModeKey(modeName);
                  const tonicPitchClass =
                    typeof tonicValue === "number" ? normalisePitchClass(Number(tonicValue)) : null;
                  const computedIntervals = resolvedModeKey ? MODE_INTERVALS[resolvedModeKey] : undefined;
                  const computedScalePitchClasses =
                    tonicPitchClass !== null && computedIntervals
                      ? computedIntervals.map((interval) => normalisePitchClass(tonicPitchClass + interval))
                      : undefined;
                  const cacheKey =
                    typeof modeName === "string" && typeof tonicValue === "number"
                      ? `${modeName}:${tonicValue}`
                      : null;
                  const cachedScaleInfo = cacheKey ? scaleCacheRef.current.get(cacheKey) : undefined;
                  const cachedScaleNotes = cachedScaleInfo?.pitchClassNames ?? [];
                  const cachedScaleNumbers = cachedScaleInfo?.pitchClasses
                    ? cachedScaleInfo.pitchClasses.map((value) => normalisePitchClass(Number(value)))
                    : [];

                  const scaleNotes =
                    analysisStep.scalePitchClassNames && analysisStep.scalePitchClassNames.length > 0
                      ? analysisStep.scalePitchClassNames
                      : cachedScaleNotes;

                  const scalePitchClassesRaw = Array.isArray(analysisStep.scalePitchClasses)
                    ? analysisStep.scalePitchClasses.map((value) => normalisePitchClass(Number(value)))
                    : undefined;
                  scalePitchClasses =
                    computedScalePitchClasses && computedScalePitchClasses.length > 0
                      ? computedScalePitchClasses
                      : scalePitchClassesRaw && scalePitchClassesRaw.length > 0
                        ? scalePitchClassesRaw
                        : cachedScaleNumbers;

                  const fallbackScaleNames =
                    scalePitchClasses.length > 0
                      ? scalePitchClasses.map((pc) => formatPitchClassLabel(pc))
                      : [];
                  scalePitchClassNames =
                    analysisStep.scalePitchClassNames && analysisStep.scalePitchClassNames.length > 0
                      ? analysisStep.scalePitchClassNames
                      : fallbackScaleNames.length > 0
                        ? fallbackScaleNames
                        : scaleNotes;

                  const deviationRaw = Array.isArray(analysisStep.scaleDeviationPitchClasses)
                    ? analysisStep.scaleDeviationPitchClasses.map((value) => normalisePitchClass(Number(value)))
                    : cachedScaleInfo?.diffPitchClasses
                      ? cachedScaleInfo.diffPitchClasses.map((value) => normalisePitchClass(Number(value)))
                      : [];
                  scaleDeviationPitchClasses = Array.from(new Set(deviationRaw)).sort(
                    (a, b) => a - b
                  );
                  scaleDeviationNames =
                    analysisStep.scaleDeviationPitchClassNames &&
                      analysisStep.scaleDeviationPitchClassNames.length > 0
                      ? analysisStep.scaleDeviationPitchClassNames
                      : cachedScaleInfo?.diffPitchClassNames && cachedScaleInfo.diffPitchClassNames.length > 0
                        ? cachedScaleInfo.diffPitchClassNames
                        : scaleDeviationPitchClasses.map((pc) => formatPitchClassLabel(pc));

                  if (tonicPitchClass !== null && scalePitchClasses.length > 0) {
                    const idx = scalePitchClasses.findIndex((value) => value === tonicPitchClass);
                    if (idx >= 0 && scalePitchClassNames[idx]) {
                      scaleRootName = scalePitchClassNames[idx];
                    }
                  }
                  if (!scaleRootName && scalePitchClassNames.length > 0) {
                    scaleRootName = scalePitchClassNames[0];
                  }
                  if (!scaleRootName && scaleNotes.length > 0) {
                    scaleRootName = scaleNotes[0];
                  }

                  scaleLabel =
                    scaleRootName && analysisStep.mode
                      ? `${scaleRootName} ${analysisStep.mode}`
                      : analysisStep.key || analysisStep.mode || "Scale";

                  const degreeModeKey = resolvedModeKey ?? "Ionian";
                  const backendDegreeLabels =
                    Array.isArray(analysisStep.scaleDegreeLabels) &&
                    analysisStep.scaleDegreeLabels.length === scalePitchClasses.length
                      ? analysisStep.scaleDegreeLabels
                      : undefined;
                  degreeLabels =
                    backendDegreeLabels ??
                    getModeDegreeLabels(degreeModeKey, scalePitchClasses.length);
                }

                if (scalePitchClassNames.length > 0) {
                  overlays.push({
                    id: `scale-${index}`,
                    notes: scalePitchClassNames,
                    label: scaleLabel,
                    scaleMode: scaleRenderMode === "custom" ? customScaleMode : analysisStep?.mode ?? undefined,
                    scaleRoot: scaleRootName,
                    pitchClassNumbers: scalePitchClasses,
                    degreeLabels
                  });
                }

                if (scaleDeviationPitchClasses.length > 0) {
                  overlays.push({
                    id: `scale-diff-${index}`,
                    notes: scaleDeviationNames,
                    color: "transparent",
                    pitchClassNumbers: scaleDeviationPitchClasses,
                    useOutline: true,
                    outlineColor: DEFAULT_SCALE_DIFF_OUTLINE_COLOR,
                    strokeWidth: DEFAULT_SCALE_DIFF_STROKE_WIDTH,
                    scaleMode: analysisStep?.mode ?? undefined,
                    scaleRoot: scaleRootName
                  });
                }

                const setChordModeForRow = (mode: "positions" | "chromatic") =>
                  setChordColorModes((prev) => {
                    if (mode === "positions") {
                      if (prev[index] === undefined) {
                        return prev;
                      }
                      const { [index]: _, ...rest } = prev;
                      return rest;
                    }
                    if (prev[index] === mode) {
                      return prev;
                    }
                    return { ...prev, [index]: mode };
                  });

                if (voiceStep?.positions?.length) {
                  const chordPitchClasses = Array.isArray(voiceStep.pitchClasses)
                    ? Array.from(
                        new Set(
                          voiceStep.pitchClasses.map((value) => normalisePitchClass(Number(value)))
                        )
                      ).sort((a, b) => a - b)
                    : [];

                  if (chordColorMode === "chromatic" && chordPitchClasses.length > 0) {
                    overlays.push({
                      id: `chord-pitch-${index}`,
                      pitchClassNumbers: chordPitchClasses,
                      label: "Chord",
                      categorical: true
                    });
                    overlays.push({
                      id: `chord-positions-${index}`,
                      positions: voiceStep.positions,
                      color: "transparent",
                      label: "Fingering",
                      useOutline: true,
                      outlineColor: DEFAULT_CHORD_COLOR,
                      strokeWidth: 2
                    });
                  } else if (voiceStep.positions.length) {
                    overlays.push({
                      id: `chord-${index}`,
                      positions: voiceStep.positions,
                      color: DEFAULT_CHORD_COLOR,
                      label: "Chord"
                    });
                  }
                }

                let diagramContent: JSX.Element;
                const isLoading =
                  tuningMode === "optimal" ? optimalState === "loading" : voiceState === "loading";

                if (overlays.length > 0) {
                  diagramContent = (
                    <FretboardOverlayDiagram
                      tuning={currentTuning}
                      overlays={overlays}
                      serverUrl={serverUrl}
                    />
                  );
                } else if (isLoading) {
                  diagramContent = <div className="status info">Preparing fretboard layout…</div>;
                } else {
                  diagramContent = <div className="status">No fretboard voicing returned for this chord.</div>;
                }

                return (
                  <div
                    key={`progression-row-${index}`}
                    className={
                      activeLoopIndex === index
                        ? "progression-row progression-row--active"
                        : "progression-row"
                    }
                  >
                    <div className="progression-row-info">
                      <div className="progression-row-header">
                        <span className="progression-row-index">{index + 1}</span>
                        <div>
                          <strong>{chordLabel || "Chord"}</strong>
                          {analysisStep?.function && (
                            <span className="progression-row-subtitle">{analysisStep.function}</span>
                          )}
                        </div>
                      </div>
                      <dl className="progression-row-details">
                        {[
                          {
                            key: "chord",
                            label: "Chord",
                            value: chordLabel || "—"
                          },
                          {
                            key: "degree",
                            label: "Degree",
                            value: analysisStep?.degree || "—"
                          },
                          {
                            key: "key",
                            label: "Key",
                            value: analysisStep?.key || "—"
                          },
                          {
                            key: "roman",
                            label: "Roman Numeral",
                            value: analysisStep?.romanNumeral || "—"
                          }
                        ].map((entry) => (
                          <Fragment key={`${index}-${entry.key}`}>
                            <dt className="analysis-label">{entry.label}</dt>
                            <dd>{entry.value}</dd>
                          </Fragment>
                        ))}
                      </dl>
                    </div>
                    {voiceStep?.positions?.length ? (
                      <div className="fretboard-controls">
                        <span>Chord Rendering</span>
                        <div className="toggle-group">
                          <button
                            type="button"
                            className={chordColorMode === "positions" ? "active" : ""}
                            onClick={() => setChordModeForRow("positions")}
                          >
                            Fingering
                          </button>
                          <button
                            type="button"
                            className={chordColorMode === "chromatic" ? "active" : ""}
                            onClick={() => setChordModeForRow("chromatic")}
                          >
                            Chromatic
                          </button>
                        </div>
                      </div>
                    ) : null}
                    <div className="progression-row-diagram">{diagramContent}</div>
                  </div>
                );
              })}
            </div>
          </section>
        )}
        </div>
      )}
    </div>
  );
}

async function fetchScaleNotes(
  serverUrl: string,
  mode: string,
  tonic: number,
  signal?: AbortSignal
): Promise<ScaleNotesResponsePayload> {
  const empty: ScaleNotesResponsePayload = {
    pitchClasses: [],
    pitchClassNames: [],
    diffPitchClasses: [],
    diffPitchClassNames: []
  };
  if (!serverUrl) {
    return empty;
  }
  try {
    const response = await fetch(`${normaliseUrl(serverUrl)}/scale-notes`, {
      method: "POST",
      headers: {
        "Content-Type": "application/json"
      },
      body: JSON.stringify({ mode, tonic }),
      signal
    });
    if (!response.ok) {
      const detail = await response.json().catch(() => ({}));
      const errMessage =
        (detail && typeof detail.error === "string" && detail.error) ||
        `${response.status} ${response.statusText}`;
      throw new Error(errMessage);
    }
    const payload = (await response.json()) as ScaleNotesResponsePayload;
    return {
      pitchClasses: Array.isArray(payload.pitchClasses) ? payload.pitchClasses : [],
      pitchClassNames: Array.isArray(payload.pitchClassNames) ? payload.pitchClassNames : [],
      diffPitchClasses: Array.isArray(payload.diffPitchClasses) ? payload.diffPitchClasses : [],
      diffPitchClassNames: Array.isArray(payload.diffPitchClassNames) ? payload.diffPitchClassNames : []
    } satisfies ScaleNotesResponsePayload;
  } catch (error) {
    if (error instanceof DOMException && error.name === "AbortError") {
      return empty;
    }
    throw error;
  }
}

export default App;
