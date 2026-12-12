import { ChangeEvent, useCallback, useEffect, useMemo, useState, useRef } from "react";
import FretboardOverlayDiagram, {
  type FretboardOverlaySet,
  DEFAULT_FRET_COUNT
} from "./FretboardOverlayDiagram";
import type { OpenSheetMusicDisplay } from "opensheetmusicdisplay";

type MusicXmlVoiceSummary = {
  voiceId: string;
  label: string;
  partId: string;
  partName: string;
  voiceNumber: string;
  noteCount: number;
  start: number;
  end: number;
  duration: number;
  firstMeasure?: number | null;
  lastMeasure?: number | null;
  lowestMidi?: number | null;
  highestMidi?: number | null;
};

type MusicXmlLookupResponse = {
  composer: string;
  title: string;
  identifier: string;
  musicXml?: string | null;
  voices: MusicXmlVoiceSummary[];
  catalogSize: number;
};

type MusicXmlRenderedNote = {
  sequenceIndex: number;
  absoluteIndex: number;
  start: number;
  end: number;
  duration: number;
  relativeStart: number;
  relativeEnd: number;
  relativeDuration: number;
  measure: number;
  midi: number;
  pitchClass: number;
  pitchClassName: string;
  noteName: string;
  octave?: number | null;
  color: string;
};

type FretboardOccurrence = {
  string: number;
  fret: number;
  pitchClass: number;
  pitchClassName: string;
  octave: number | null;
  noteName: string;
};

type MusicXmlRenderResponse = {
  composer: string;
  title: string;
  identifier: string;
  voiceId: string;
  voiceLabel: string;
  window: {
    start: number;
    end: number;
    duration: number;
  };
  notes: MusicXmlRenderedNote[];
  pitchClasses: number[];
  pitchClassNames: string[];
  occurrences: FretboardOccurrence[];
  firstMeasure?: number | null;
  lastMeasure?: number | null;
};

type MusicXmlSearchEntry = {
  composer: string;
  title: string;
  identifier: string;
};

type MusicXmlSearchResponse = {
  matches: MusicXmlSearchEntry[];
};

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

type MusicXmlGroupMode = "onset" | "measure";

type MusicXmlAnalysisGroup = {
  id: string;
  label: string;
  measureNumber: number | null;
  onsetSeconds: number | null;
  pitchClasses: number[];
};

type MeasureVoiceOnset = {
  id: string;
  label: string;
  startSeconds: number;
  pitchClasses: number[];
  pitchClassColorMap: Record<number, string>;
  degreeLabels: Record<number, string>;
  onsetColor: string;
};

type MeasureVoiceDiagram = {
  voiceId: string;
  voiceLabel: string;
  onsets: MeasureVoiceOnset[];
  subtitle?: string | null;
};

type MeasureFretboardGroup = {
  id: string;
  label: string;
  measureNumber: number | null;
  subtitle?: string | null;
  voices: MeasureVoiceDiagram[];
};

type VoiceMeasureOnset = {
  startSeconds: number;
  pitchClasses: Set<number>;
};

type VoiceMeasureData = {
  startSeconds: number;
  endSeconds: number;
  onsets: Map<number, VoiceMeasureOnset>;
  noteCount: number;
};

const PRESET_OPTIONS: Array<{ label: string; value: AnalysisPreset }> = [
  { label: "Major / Minor (T–S–D)", value: "MajorMinorTSD" },
  { label: "Major / Minor (Diatonic)", value: "MajorMinorDiatonic" },
  { label: "Modal (T–S–D)", value: "ModalTSD" },
  { label: "Modal (Diatonic)", value: "ModalDiatonic" }
];

const VIRIDIS_COLORS: readonly string[] = [
  "#440154",
  "#481567",
  "#482677",
  "#453781",
  "#3F4A8A",
  "#39568C",
  "#31688E",
  "#2D708E",
  "#287D8E",
  "#238A8D",
  "#1F968B",
  "#20A387",
  "#29AF7F",
  "#3CBB75",
  "#55C667",
  "#73D055",
  "#95D840",
  "#B8DE29",
  "#DCE319",
  "#FDE725"
] as const;

const onsetColorForIndex = (index: number, total: number): string => {
  if (total <= 1) {
    return VIRIDIS_COLORS[0] ?? "#440154";
  }
  const clampedIndex = Math.max(0, Math.min(total - 1, index));
  const ratio = clampedIndex / (total - 1);
  const paletteIndex = Math.min(
    VIRIDIS_COLORS.length - 1,
    Math.round(ratio * (VIRIDIS_COLORS.length - 1))
  );
  return VIRIDIS_COLORS[paletteIndex] ?? VIRIDIS_COLORS[0] ?? "#440154";
};

const DEFAULT_TUNING_DISPLAY = "E2,A2,D3,G3,B3,E4";

const DEFAULT_PRESET: AnalysisPreset = "ModalDiatonic";

const normalizePitchClass = (value: number): number => ((value % 12) + 12) % 12;

const formatPitchClassLabel = (pitchClass: number): string => {
  const normalized = normalizePitchClass(pitchClass);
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
  return CHROMATIC_NAMES[normalized] ?? `PC${normalized}`;
};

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
  if (MODE_INTERVALS[trimmed]) {
    return trimmed;
  }
  const normalized = trimmed.replace(/\s+/g, "");
  if (MODE_INTERVALS[normalized]) {
    return normalized;
  }
  const canonical = normalized.charAt(0).toUpperCase() + normalized.slice(1).toLowerCase();
  return MODE_INTERVALS[canonical] ? canonical : null;
};

const getModeDegreeLabels = (modeKey: string, length: number): string[] => {
  const resolved = resolveModeKey(modeKey) ?? modeKey;
  const explicit = MODE_DEGREE_LABELS[resolved];
  if (explicit && explicit.length >= length) {
    return explicit.slice(0, length);
  }
  const majorDegrees = ["1", "2", "3", "4", "5", "6", "7"];
  const intervals = MODE_INTERVALS[resolved] ?? MODE_INTERVALS.Ionian;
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

const buildDegreeLabelRecord = (step: HarmonicStepResponse | null): Record<number, string> => {
  if (!step) {
    return {};
  }
  const scalePitchClasses = step.scalePitchClasses?.map(normalizePitchClass) ?? [];
  if (scalePitchClasses.length === 0) {
    return {};
  }
  const modeKey = resolveModeKey(step.mode) ?? step.mode ?? "Ionian";
  const degreeLabels =
    step.scaleDegreeLabels && step.scaleDegreeLabels.length === scalePitchClasses.length
      ? step.scaleDegreeLabels
      : getModeDegreeLabels(modeKey, scalePitchClasses.length);
  const record: Record<number, string> = {};
  scalePitchClasses.forEach((pc, idx) => {
    record[pc] = degreeLabels[idx] ?? `${idx + 1}`;
  });
  return record;
};

const buildPitchClassColorRecord = (
  pitchClasses: number[],
  onsetColor: string
): Record<number, string> => {
  const record: Record<number, string> = {};
  pitchClasses.forEach((pc) => {
    const normalized = normalizePitchClass(pc);
    record[normalized] = onsetColor;
  });
  return record;
};

type SerializedTuningEntry = string | number | { pitch: string; octave?: number };

const splitPitchAndOctave = (token: string): { pitch: string; octave?: number } => {
  const trimmed = token.trim();
  if (!trimmed) {
    return { pitch: trimmed };
  }
  const match = trimmed.match(/^([A-Ga-g])([#sSbB]?)(-?\d+)?$/);
  if (match) {
    const letter = match[1]!.toUpperCase();
    const accidentalRaw = match[2] ?? "";
    const accidental = accidentalRaw.replace(/s/gi, "#").replace(/b/gi, "b");
    const pitch = `${letter}${accidental.toUpperCase()}`;
    const octave = match[3] ? Number.parseInt(match[3]!, 10) : undefined;
    return { pitch, octave: Number.isNaN(octave) ? undefined : octave };
  }
  return { pitch: trimmed.toUpperCase() };
};

const serializeTuningValue = (entry: string): SerializedTuningEntry => {
  const { pitch, octave } = splitPitchAndOctave(entry);
  if (octave !== undefined) {
    return { pitch, octave };
  }
  return { pitch };
};

const normaliseTuningEntries = (entries: string[]): string[] =>
  entries.map((entry) => {
    const { pitch, octave } = splitPitchAndOctave(entry);
    if (octave !== undefined) {
      return `${pitch}${octave}`;
    }
    return pitch;
  });

const normaliseUrl = (raw: string): string => raw.replace(/\/+$/, "");

let osmdModulePromise:
  | Promise<typeof import("opensheetmusicdisplay")>
  | null = null;

const loadOsmdModule = () => {
  if (!osmdModulePromise) {
    osmdModulePromise = import("opensheetmusicdisplay");
  }
  return osmdModulePromise;
};

function MusicXmlViewer({
  xml,
  highlightVoices: _highlightVoices,
  onOsmdReady
}: {
  xml: string | null;
  highlightVoices?: string[];
  onOsmdReady?: (instance: OpenSheetMusicDisplay | null) => void;
}) {
  const containerRef = useRef<HTMLDivElement>(null);
  const osmdInstanceRef = useRef<OpenSheetMusicDisplay | null>(null);
  void _highlightVoices;

  useEffect(() => {
    let cancelled = false;
    const container = containerRef.current;
  if (!container) {
    return undefined;
  }
  if (!xml) {
    container.innerHTML = "";
    osmdInstanceRef.current = null;
    onOsmdReady?.(null);
    return undefined;
  }

    container.innerHTML = "Rendering MusicXML…";

    (async () => {
      try {
        if (!containerRef.current || cancelled) {
          return;
        }
        const { OpenSheetMusicDisplay } = await loadOsmdModule();
        if (!containerRef.current || cancelled) {
          return;
        }
        const target = containerRef.current;
        let osmd = osmdInstanceRef.current;
        if (!osmd) {
          osmd = new OpenSheetMusicDisplay(target, {
            autoResize: true,
            backend: "canvas",
            drawingParameters: "compacttight",
            drawTitle: false,
            drawSubtitle: false,
            drawComposer: false,
            drawLyricist: false
          });
          osmdInstanceRef.current = osmd;
        } else {
          const reusableOsmd = osmd as OpenSheetMusicDisplay & {
            setContainer?: (container: HTMLElement) => void;
          };
          reusableOsmd.setContainer?.(target);
        }
        osmd.setOptions({
          cursorsOptions: [
            { type: 0, color: "#33e02f", alpha: 0.55, follow: true },
            { type: 3, color: "#999999", alpha: 0.12, follow: false }
          ]
        });
        osmd.clear();
        await osmd.load(xml);
        await osmd.render();
        osmd.enableOrDisableCursors(true);
        const mainCursor = osmd.cursors?.[0];
        if (mainCursor) {
          mainCursor.reset();
          mainCursor.hide();
        }
        const measureCursor = osmd.cursors?.[1];
        if (measureCursor) {
          measureCursor.reset();
          measureCursor.show();
        }
        onOsmdReady?.(osmd);
      } catch (err) {
        if (!containerRef.current || cancelled) {
          return;
        }
        containerRef.current.innerHTML = "";
        const pre = document.createElement("pre");
        pre.className = "musicxml-raw";
        pre.textContent = xml;
        containerRef.current.appendChild(pre);
        osmdInstanceRef.current = null;
        onOsmdReady?.(null);
      }
    })();

    return () => {
      cancelled = true;
      if (!xml) {
        onOsmdReady?.(null);
      }
    };
  }, [xml, onOsmdReady]);

  return <div ref={containerRef} className="musicxml-viewer" />;
}

type BasicPianoRollProps = {
  notes: MusicXmlRenderedNote[];
  windowDuration: number;
  height?: number;
  width?: number;
};

function BasicPianoRoll({ notes, windowDuration, height = 180, width = 800 }: BasicPianoRollProps) {
  const duration = windowDuration > 0 ? windowDuration : 1;
  if (notes.length === 0) {
    return <div className="piano-roll-empty">No notes in the selected range.</div>;
  }
  const midiValues = notes.map((note) => note.midi);
  const minMidi = Math.min(...midiValues);
  const maxMidi = Math.max(...midiValues);
  const pitchRange = Math.max(1, maxMidi - minMidi + 1);
  const pitchHeight = height / pitchRange;

  return (
    <svg
      className="piano-roll"
      viewBox={`0 0 ${width} ${height}`}
      role="img"
      aria-label="Piano roll preview of the selected voices"
    >
      {notes.map((note) => {
        const x = Math.max(0, (note.relativeStart / duration) * width);
        const w = Math.max(3, (note.relativeDuration / duration) * width);
        const y = (maxMidi - note.midi) * pitchHeight;
        return (
          <g key={`${note.sequenceIndex}-${note.absoluteIndex}-${note.midi}`}>
            <rect
              x={x}
              y={y}
              width={w}
              height={pitchHeight - 2}
              fill={note.color}
              opacity={0.85}
              rx={2}
              ry={2}
            />
            {pitchHeight >= 16 && (
              <text
                x={x + 4}
                y={y + pitchHeight / 2}
                dominantBaseline="middle"
                fontSize={Math.min(12, pitchHeight - 4)}
                fill="#0f172a"
              >
                {note.noteName}
              </text>
            )}
          </g>
        );
      })}
      <line
        x1={0}
        x2={width}
        y1={height - 1}
        y2={height - 1}
        stroke="#64748b"
        strokeWidth={1}
      />
    </svg>
  );
}

type MusicXmlExplorerProps = {
  serverUrl: string;
  onServerUrlChange?: (value: string) => void;
};

export default function MusicXmlExplorer({ serverUrl, onServerUrlChange }: MusicXmlExplorerProps) {
  const [composer, setComposer] = useState("");
  const [title, setTitle] = useState("");
  const [lookupState, setLookupState] = useState<"idle" | "loading" | "done" | "error">("idle");
  const [lookupError, setLookupError] = useState<string | null>(null);
  const [lookupResult, setLookupResult] = useState<MusicXmlLookupResponse | null>(null);
  const [selectedVoiceId, setSelectedVoiceId] = useState<string | null>(null);
  const [selectedVoices, setSelectedVoices] = useState<string[]>([]);
  const [startMeasureInput, setStartMeasureInput] = useState<string>("");
  const [endMeasureInput, setEndMeasureInput] = useState<string>("");
  const [transposeInput, setTransposeInput] = useState<string>("0");
  const [tuningInput, setTuningInput] = useState<string>(DEFAULT_TUNING_DISPLAY);
  const [maxFretsInput, setMaxFretsInput] = useState<string>(DEFAULT_FRET_COUNT.toString(10));
  const [preset, setPreset] = useState<AnalysisPreset>(DEFAULT_PRESET);

  const [searchState, setSearchState] = useState<"idle" | "loading" | "success" | "error">("idle");
  const [searchError, setSearchError] = useState<string | null>(null);
  const [searchResults, setSearchResults] = useState<MusicXmlSearchEntry[]>([]);
  const [renderState, setRenderState] = useState<"idle" | "loading" | "success" | "error">("idle");
  const [renderError, setRenderError] = useState<string | null>(null);
  const [voiceRenderMap, setVoiceRenderMap] = useState<Map<string, MusicXmlRenderResponse>>(new Map());
  const [analysis, setAnalysis] = useState<AnalyzeResponse | null>(null);
  const [measureFretboardGroups, setMeasureFretboardGroups] = useState<MeasureFretboardGroup[]>([]);
  const [activeMeasureId, setActiveMeasureId] = useState<string | null>(null);
  const [tuningDisplay, setTuningDisplay] = useState<string[]>(normaliseTuningEntries(DEFAULT_TUNING_DISPLAY.split(/[,\s]+/).filter(Boolean)));
  const [timelineNotes, setTimelineNotes] = useState<MusicXmlRenderedNote[]>([]);
  const [analysisGroups, setAnalysisGroups] = useState<MusicXmlAnalysisGroup[]>([]);
  const [groupingMode, setGroupingMode] = useState<MusicXmlGroupMode>("measure");
  const [activeGroupIndex, setActiveGroupIndex] = useState<number | null>(null);
  const [osmdInstance, setOsmdInstance] = useState<OpenSheetMusicDisplay | null>(null);

  const maxFretsValue = Number.parseInt(maxFretsInput, 10) || DEFAULT_FRET_COUNT;

  const normalizedServerUrl = useMemo(() => normaliseUrl(serverUrl), [serverUrl]);
  const handleOsmdReady = useCallback((instance: OpenSheetMusicDisplay | null) => {
    setOsmdInstance(instance);
  }, []);

  const highlightMeasure = useCallback(
    (measureNumber: number | null) => {
      if (!osmdInstance || !osmdInstance.cursors || osmdInstance.cursors.length < 2) {
        return;
      }
      const measureCursor = osmdInstance.cursors[1];
      if (!measureCursor) {
        return;
      }
      // eslint-disable-next-line @typescript-eslint/no-explicit-any
      const getMeasureNumber = (cursor: any): number | null =>
        cursor?.Iterator?.CurrentMeasure?.ParentSourceMeasure?.MeasureNumber ??
        cursor?.Iterator?.CurrentMeasure?.MeasureNumber ??
        null;
      measureCursor.reset();
      if (measureNumber == null) {
        measureCursor.hide();
        return;
      }
      let guard = 0;
      let currentMeasure = getMeasureNumber(measureCursor);
      while (
        currentMeasure !== measureNumber &&
        guard < 2000 &&
        // eslint-disable-next-line @typescript-eslint/no-explicit-any
        !(measureCursor as any).Iterator?.EndReached
      ) {
        measureCursor.next();
        guard += 1;
        currentMeasure = getMeasureNumber(measureCursor);
      }
      measureCursor.show();
    },
    [osmdInstance]
  );

  const focusGroup = useCallback(
    (index: number) => {
      if (!analysisGroups[index]) {
        return;
      }
      setActiveGroupIndex((prev) => (prev === index ? prev : index));
      const measureNumber = analysisGroups[index].measureNumber;
      highlightMeasure(measureNumber);
      if (measureNumber != null) {
        const measureGroup = measureFretboardGroups.find(
          (group) => group.measureNumber === measureNumber
        );
        if (measureGroup) {
          setActiveMeasureId(measureGroup.id);
        }
      }
    },
    [analysisGroups, highlightMeasure, measureFretboardGroups]
  );

  useEffect(() => {
    if (!osmdInstance) {
      return;
    }
    if (activeGroupIndex != null && analysisGroups[activeGroupIndex]) {
      highlightMeasure(analysisGroups[activeGroupIndex].measureNumber);
    }
  }, [osmdInstance, activeGroupIndex, analysisGroups, highlightMeasure]);

  useEffect(() => {
    if (activeMeasureId == null) {
      highlightMeasure(null);
      return;
    }
    const measureGroup = measureFretboardGroups.find((group) => group.id === activeMeasureId);
    highlightMeasure(measureGroup?.measureNumber ?? null);
  }, [activeMeasureId, measureFretboardGroups, highlightMeasure]);

  useEffect(() => {
    if (lookupResult && !selectedVoiceId && lookupResult.voices.length > 0) {
      const firstVoice = lookupResult.voices[0]!;
      setSelectedVoiceId(firstVoice.voiceId);
      setSelectedVoices([firstVoice.voiceId]);
      setStartMeasureInput(
        firstVoice.firstMeasure != null ? String(firstVoice.firstMeasure) : ""
      );
      setEndMeasureInput(
        firstVoice.lastMeasure != null ? String(firstVoice.lastMeasure) : ""
      );
    }
  }, [lookupResult, selectedVoiceId]);

  useEffect(() => {
    if (!selectedVoiceId) {
      return;
    }
    setSelectedVoices((prev) => {
      if (prev.includes(selectedVoiceId)) {
        return prev;
      }
      return [selectedVoiceId, ...prev];
    });
  }, [selectedVoiceId]);

  const handleLookup = async (override?: { composer?: string; title?: string }) => {
    const composerValue = (override?.composer ?? composer).trim();
    const titleValue = (override?.title ?? title).trim();
    if (override?.composer) {
      setComposer(override.composer);
    }
    if (override?.title) {
      setTitle(override.title);
    }
    if (!composerValue || !titleValue) {
      setLookupError("Please provide both composer and title.");
      return;
    }
    setSearchResults([]);
    setSearchError(null);
    setSearchState("idle");
    setLookupState("loading");
    setLookupError(null);
    setRenderState("idle");
    setRenderError(null);
    setVoiceRenderMap(new Map());
    setAnalysis(null);
    setAnalysisGroups([]);
    setActiveGroupIndex(null);
    setGroupingMode("measure");
    highlightMeasure(null);
    setTimelineNotes([]);
    setMeasureFretboardGroups([]);
    setActiveMeasureId(null);
    setSelectedVoiceId(null);
    setSelectedVoices([]);
    try {
      const response = await fetch(`${normalizedServerUrl}/musicxml/lookup`, {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({
          composer: composerValue,
          title: titleValue,
          includeXml: true
        })
      });
      if (!response.ok) {
        const detail = await response.json().catch(() => ({}));
        const message =
          (detail && typeof detail.error === "string" && detail.error) ||
          `${response.status} ${response.statusText}`;
        throw new Error(message);
      }
      const payload = (await response.json()) as MusicXmlLookupResponse;
      setLookupResult(payload);
      setLookupState("done");
      if (payload.voices.length === 0) {
        setLookupError("The catalog entry does not contain any voices.");
      }
    } catch (err) {
      const message = err instanceof Error ? err.message : "Lookup failed.";
      setLookupError(message);
      setLookupState("error");
    }
  };

  const handleSearch = async () => {
    const composerTerm = composer.trim();
    const titleTerm = title.trim();
    if (!composerTerm && !titleTerm) {
      setSearchResults([]);
      setSearchState("error");
      setSearchError("Enter a composer or title to search.");
      return;
    }
    setSearchState("loading");
    setSearchError(null);
    setSearchResults([]);
    try {
      const response = await fetch(`${normalizedServerUrl}/musicxml/search`, {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({
          composer: composerTerm || undefined,
          title: titleTerm || undefined,
          limit: 25
        })
      });
      if (!response.ok) {
        const detail = await response.json().catch(() => ({}));
        const message =
          (detail && typeof detail.error === "string" && detail.error) ||
          `${response.status} ${response.statusText}`;
        throw new Error(message);
      }
      const payload = (await response.json()) as MusicXmlSearchResponse;
      setSearchResults(payload.matches);
      if (payload.matches.length === 0) {
        setSearchError("No catalog entries matched your search.");
        setSearchState("success");
      } else {
        setSearchState("success");
      }
    } catch (err) {
      const message = err instanceof Error ? err.message : "Catalog search failed.";
      setSearchError(message);
      setSearchState("error");
    }
  };

  const applySearchResult = async (entry: MusicXmlSearchEntry) => {
    setComposer(entry.composer);
    setTitle(entry.title);
    setSelectedVoiceId(null);
    setSelectedVoices([]);
    await handleLookup({ composer: entry.composer, title: entry.title });
  };

  const handlePrimaryVoiceChange = (event: ChangeEvent<HTMLSelectElement>) => {
    const nextVoiceId = event.target.value || null;
    setSelectedVoiceId(nextVoiceId);
    if (nextVoiceId) {
      setSelectedVoices((prev) => {
        if (prev.includes(nextVoiceId)) {
          return prev;
        }
        return [nextVoiceId, ...prev];
      });
    }
  };

  const handleIncludedVoicesChange = (event: ChangeEvent<HTMLSelectElement>) => {
    const selectedValues = Array.from(event.target.selectedOptions, (option) => option.value);
    const nextPrimary = selectedVoiceId ?? selectedValues[0] ?? null;
    if (!selectedVoiceId && nextPrimary) {
      setSelectedVoiceId(nextPrimary);
    }
    const merged = nextPrimary ? [nextPrimary, ...selectedValues] : selectedValues;
    const deduped = Array.from(new Set(merged));
    setSelectedVoices(deduped);
  };

  const handleRenderSelection = async () => {
    if (!lookupResult) {
      setRenderError("Lookup a piece before rendering voices.");
      return;
    }
    if (!selectedVoiceId) {
      setRenderError("Select a primary voice to render.");
      return;
    }
    const voicesToRender = Array.from(
      new Set([selectedVoiceId, ...selectedVoices].filter((value): value is string => Boolean(value)))
    );
    if (voicesToRender.length === 0) {
      setRenderError("Select at least one voice to include.");
      return;
    }
    const tuningTokens = tuningInput
      .split(/[,\s]+/)
      .map((token) => token.trim())
      .filter(Boolean);
    if (tuningTokens.length === 0) {
      setRenderError("Provide at least one tuning string.");
      return;
    }
    const transpose = Number.parseInt(transposeInput, 10) || 0;
    const maxFrets = Number.parseInt(maxFretsInput, 10) || DEFAULT_FRET_COUNT;
    const serializedTuning = tuningTokens.map(serializeTuningValue);
    setTuningDisplay(normaliseTuningEntries(tuningTokens));

    const startMeasure = Number.parseInt(startMeasureInput, 10);
    const endMeasure = Number.parseInt(endMeasureInput, 10);
    const startMeasureValid = Number.isFinite(startMeasure) ? startMeasure : undefined;
    const endMeasureValid = Number.isFinite(endMeasure) ? endMeasure : undefined;

    setRenderState("loading");
    setRenderError(null);
    setAnalysis(null);
    setMeasureFretboardGroups([]);
    setActiveMeasureId(null);
    setTimelineNotes([]);
    setAnalysisGroups([]);
    setGroupingMode("measure");
    setActiveGroupIndex(null);
    highlightMeasure(null);

    try {
      const renderResponses = await Promise.all(
        voicesToRender.map(async (voice) => {
          const body: Record<string, unknown> = {
            composer: lookupResult.composer,
            title: lookupResult.title,
            voiceId: voice,
            transpose,
            tuning: serializedTuning,
            maxFrets
          };
          if (startMeasureValid && startMeasureValid > 0) {
            body.startMeasure = startMeasureValid;
          }
          if (endMeasureValid && endMeasureValid > 0) {
            body.endMeasure = endMeasureValid;
          }
          const response = await fetch(`${normalizedServerUrl}/musicxml/render`, {
            method: "POST",
            headers: { "Content-Type": "application/json" },
            body: JSON.stringify(body)
          });
          if (!response.ok) {
            const detail = await response.json().catch(() => ({}));
            const message =
              (detail && typeof detail.error === "string" && detail.error) ||
              `${response.status} ${response.statusText}`;
            throw new Error(message);
          }
          return (await response.json()) as MusicXmlRenderResponse;
        })
      );

      const renderMap = new Map<string, MusicXmlRenderResponse>();
      renderResponses.forEach((response) => {
        renderMap.set(response.voiceId, response);
      });
      setVoiceRenderMap(renderMap);
      const groupingModeNext: MusicXmlGroupMode = groupingMode;
      const onsetMap = new Map<number, { pitchClasses: Set<number>; measure?: number }>();
      const measureMap = new Map<number, { pitchClasses: Set<number>; onsetSeconds: number | null }>();
      const timelineList: MusicXmlRenderedNote[] = [];
      const voiceMeasureOnsets = new Map<string, Map<number, VoiceMeasureData>>();
      const measureNumbers = new Set<number>();
      renderResponses.forEach((response) => {
        response.notes.forEach((note) => {
          const onsetKey = Number(note.start.toFixed(6));
          const entry = onsetMap.get(onsetKey);
          const pitchClass = normalizePitchClass(note.pitchClass);
          if (entry) {
            entry.pitchClasses.add(pitchClass);
            if (entry.measure == null || note.measure < entry.measure) {
              entry.measure = note.measure;
            }
          } else {
            onsetMap.set(onsetKey, { pitchClasses: new Set([pitchClass]), measure: note.measure });
          }
          if (note.measure != null) {
            const measureEntry = measureMap.get(note.measure) ?? {
              pitchClasses: new Set<number>(),
              onsetSeconds: note.start
            };
            measureEntry.pitchClasses.add(pitchClass);
            measureEntry.onsetSeconds = Math.min(
              measureEntry.onsetSeconds ?? note.start,
              note.start
            );
            measureMap.set(note.measure, measureEntry);
          }
          const measureNumber = note.measure ?? 0;
          measureNumbers.add(measureNumber);
          let voiceMeasures = voiceMeasureOnsets.get(response.voiceId);
          if (!voiceMeasures) {
            voiceMeasures = new Map<number, VoiceMeasureData>();
            voiceMeasureOnsets.set(response.voiceId, voiceMeasures);
          }
          const noteEnd = Number.isFinite(note.end) ? note.end : note.start;
          let measureData = voiceMeasures.get(measureNumber);
          if (!measureData) {
            measureData = {
              startSeconds: note.start,
              endSeconds: noteEnd,
              onsets: new Map<number, VoiceMeasureOnset>(),
              noteCount: 0
            };
            voiceMeasures.set(measureNumber, measureData);
          } else {
            measureData.startSeconds = Math.min(measureData.startSeconds, note.start);
            measureData.endSeconds = Math.max(measureData.endSeconds, noteEnd);
          }
          measureData.noteCount += 1;
          let voiceOnset = measureData.onsets.get(onsetKey);
          if (!voiceOnset) {
            voiceOnset = {
              startSeconds: note.start,
              pitchClasses: new Set<number>()
            };
            measureData.onsets.set(onsetKey, voiceOnset);
          }
          voiceOnset.pitchClasses.add(pitchClass);
          if (response.voiceId === selectedVoiceId) {
            timelineList.push(note);
          }
        });
      });
      setTimelineNotes(timelineList.sort((a, b) => a.relativeStart - b.relativeStart));

      let groups: MusicXmlAnalysisGroup[] = [];
      if (groupingModeNext === "onset") {
        const sortedOnsets = Array.from(onsetMap.entries()).sort((a, b) => a[0] - b[0]);
        groups = sortedOnsets.map(([onsetSeconds, value], index) => ({
          id: `onset-${index}`,
          label:
            value.measure != null
              ? `M${value.measure} @ ${onsetSeconds.toFixed(2)}s`
              : `Onset ${index + 1}`,
          measureNumber: value.measure ?? null,
          onsetSeconds,
          pitchClasses: Array.from(value.pitchClasses).sort((a, b) => a - b)
        }));
      } else {
        const sortedMeasures = Array.from(measureMap.entries()).sort((a, b) => a[0] - b[0]);
        groups = sortedMeasures.map(([measureNumber, value]) => ({
          id: `measure-${measureNumber}`,
          label: measureNumber > 0 ? `Measure ${measureNumber}` : `Measure`,
          measureNumber: measureNumber > 0 ? measureNumber : null,
          onsetSeconds: value.onsetSeconds,
          pitchClasses: Array.from(value.pitchClasses).sort((a, b) => a - b)
        }));
      }
      groups = groups.filter((group) => group.pitchClasses.length > 0);

      if (groups.length === 0) {
        throw new Error("Selected voices did not yield any note groups.");
      }

      const progression = groups.map((group) => group.pitchClasses);

      const analyzeResponse = await fetch(`${normalizedServerUrl}/analyze`, {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({
          preset,
          progression
        })
      });
      if (!analyzeResponse.ok) {
        const detail = await analyzeResponse.json().catch(() => ({}));
        const message =
          (detail && typeof detail.error === "string" && detail.error) ||
          `${analyzeResponse.status} ${analyzeResponse.statusText}`;
        throw new Error(message);
      }
      const analysisPayload = (await analyzeResponse.json()) as AnalyzeResponse;
      setAnalysis(analysisPayload);

      const sortedMeasureNumbers = Array.from(measureNumbers).sort((a, b) => a - b);
      const analysisStepByMeasure = new Map<number, HarmonicStepResponse>();
      groups.forEach((group, index) => {
        if (group.measureNumber != null && analysisPayload.steps?.[index]) {
          analysisStepByMeasure.set(group.measureNumber, analysisPayload.steps[index]!);
        }
      });

      const measureGroupsNext = sortedMeasureNumbers
        .map((measureNumber): MeasureFretboardGroup | null => {
          const analysisStep = analysisStepByMeasure.get(measureNumber) ?? null;
          const degreeLabelsRecord = buildDegreeLabelRecord(analysisStep);

          const measureVoiceData: Array<{
            response: MusicXmlRenderResponse;
            measureData: VoiceMeasureData;
            orderedOnsets: VoiceMeasureOnset[];
          }> = [];

          renderResponses.forEach((response) => {
            const measuresForVoice = voiceMeasureOnsets.get(response.voiceId);
            const measureData = measuresForVoice?.get(measureNumber);
            if (!measureData) {
              return;
            }
            const orderedOnsets = Array.from(measureData.onsets.values()).sort(
              (a, b) => a.startSeconds - b.startSeconds
            );
            if (orderedOnsets.length === 0) {
              return;
            }
            measureVoiceData.push({ response, measureData, orderedOnsets });
          });

          if (measureVoiceData.length === 0) {
            return null;
          }

          const allOnsets = measureVoiceData.flatMap((entry) => entry.orderedOnsets);
          const totalOnsetCount = allOnsets.length;

          const voicesForMeasure: MeasureVoiceDiagram[] = measureVoiceData.map(
            ({ response, measureData, orderedOnsets }) => {
              const voiceSubtitle = `${measureData.noteCount} note${
                measureData.noteCount === 1 ? "" : "s"
              }`;
              const onsets: MeasureVoiceOnset[] = orderedOnsets.map((onset, idx) => {
                const normalizedPitchClasses = Array.from(onset.pitchClasses)
                  .map(normalizePitchClass)
                  .sort((a, b) => a - b);
                const onsetGlobalIndex = allOnsets.indexOf(onset);
                const onsetColor = onsetColorForIndex(
                  onsetGlobalIndex >= 0 ? onsetGlobalIndex : idx,
                  totalOnsetCount
                );
                const pitchClassColorMap = buildPitchClassColorRecord(
                  normalizedPitchClasses,
                  onsetColor
                );
                const offsetSeconds = onset.startSeconds - measureData.startSeconds;
                const offsetLabel = offsetSeconds >= 0.005 ? ` (+${offsetSeconds.toFixed(2)}s)` : "";
                return {
                  id: `measure-${measureNumber}-voice-${response.voiceId}-onset-${idx}`,
                  label: `Onset ${idx + 1}${offsetLabel}`,
                  startSeconds: onset.startSeconds,
                  pitchClasses: normalizedPitchClasses,
                  pitchClassColorMap,
                  degreeLabels: degreeLabelsRecord,
                  onsetColor
                };
              });
              return {
                voiceId: response.voiceId,
                voiceLabel: response.voiceLabel,
                subtitle: voiceSubtitle,
                onsets
              } satisfies MeasureVoiceDiagram;
            }
          );

          const measureLabel = measureNumber > 0 ? `Measure ${measureNumber}` : "Measure";
          const totalOnsets = voicesForMeasure.reduce((acc, voice) => acc + voice.onsets.length, 0);
          const measureSubtitle = [
            `${voicesForMeasure.length} voice${voicesForMeasure.length === 1 ? "" : "s"}`,
            `${totalOnsets} onset${totalOnsets === 1 ? "" : "s"}`
          ].join(" • ");
          return {
            id: `measure-${measureNumber}`,
            label: measureLabel,
            measureNumber: measureNumber > 0 ? measureNumber : null,
            subtitle: measureSubtitle,
            voices: voicesForMeasure
          } satisfies MeasureFretboardGroup;
        })
        .filter((group): group is MeasureFretboardGroup => group !== null);

      setGroupingMode(groupingModeNext);
      setAnalysisGroups(groups);
      setActiveGroupIndex(groups.length ? 0 : null);

      const existingActiveMeasureId = activeMeasureId;
      const nextActiveMeasureId =
        existingActiveMeasureId &&
        measureGroupsNext.some((group) => group.id === existingActiveMeasureId)
          ? existingActiveMeasureId
          : measureGroupsNext[0]?.id ?? null;

      setMeasureFretboardGroups(measureGroupsNext);
      setActiveMeasureId(nextActiveMeasureId);

      const activeMeasureGroup = nextActiveMeasureId
        ? measureGroupsNext.find((group) => group.id === nextActiveMeasureId)
        : null;
      highlightMeasure(activeMeasureGroup?.measureNumber ?? null);
      setRenderState("success");
    } catch (err) {
      const message =
        err instanceof Error ? err.message : "Unable to render the selected voices.";
      setRenderError(message);
      setRenderState("error");
      setAnalysisGroups([]);
      setActiveGroupIndex(null);
      highlightMeasure(null);
      setMeasureFretboardGroups([]);
      setActiveMeasureId(null);
    }
  };

  const primaryVoiceRender = selectedVoiceId ? voiceRenderMap.get(selectedVoiceId) ?? null : null;
  const voiceSummaries = lookupResult?.voices ?? [];
  const selectedVoiceOptions = useMemo(() => {
    const voiceIdSet = new Set(voiceSummaries.map((voice) => voice.voiceId));
    return selectedVoices.filter((voiceId) => voiceIdSet.has(voiceId));
  }, [selectedVoices, voiceSummaries]);
  const primaryVoiceSummary = useMemo(
    () => voiceSummaries.find((voice) => voice.voiceId === selectedVoiceId) ?? null,
    [selectedVoiceId, voiceSummaries]
  );
  const activeMeasureGroup = useMemo(
    () =>
      activeMeasureId
        ? measureFretboardGroups.find((group) => group.id === activeMeasureId) ?? null
        : null,
    [measureFretboardGroups, activeMeasureId]
  );
  const windowDuration = primaryVoiceRender?.window.duration ?? 0;
  const viewerHasXml = Boolean(lookupResult?.musicXml);
  const hasTimeline = timelineNotes.length > 0;
  const renderLoading = renderState === "loading";
  const lookupLoading = lookupState === "loading";

  return (
    <section className="musicxml-explorer">
      <h2>MusicXML Explorer</h2>
      <div className="musicxml-form-grid">
        <div className="field">
          <label htmlFor="musicxml-server">Server URL</label>
          <input
            id="musicxml-server"
            type="url"
            value={serverUrl}
            onChange={(event) => onServerUrlChange?.(event.target.value)}
            placeholder="http://localhost:8081"
            autoComplete="off"
          />
        </div>
        <div className="field">
          <label htmlFor="musicxml-composer">Composer</label>
          <input
            id="musicxml-composer"
            value={composer}
            onChange={(event) => setComposer(event.target.value)}
            placeholder="Bach"
          />
        </div>
        <div className="field">
          <label htmlFor="musicxml-title">Title</label>
          <input
            id="musicxml-title"
            value={title}
            onChange={(event) => setTitle(event.target.value)}
            placeholder="Prelude in C Major"
          />
        </div>
      </div>
      <div className="musicxml-search-actions">
        <button
          type="button"
          className="secondary-button"
          disabled={searchState === "loading"}
          onClick={() => {
            void handleSearch();
          }}
        >
          {searchState === "loading" ? "Searching catalog…" : "Search Catalog"}
        </button>
        <button
          type="button"
          className="primary"
          disabled={lookupLoading}
          onClick={() => {
            void handleLookup();
          }}
        >
          {lookupLoading ? "Loading piece…" : "Lookup Piece"}
        </button>
      </div>
      <div className="musicxml-layout">
        <aside className="musicxml-pane musicxml-pane--left">
          {lookupError && <div className="status error">{lookupError}</div>}
          {searchError && (
            <div className={`status ${searchState === "error" ? "error" : "info"}`}>{searchError}</div>
          )}
          {searchResults.length > 0 && (
            <div className="musicxml-search-results">
              <h3>Matches</h3>
              <ul>
                {searchResults.map((entry) => (
                  <li key={entry.identifier}>
                    <div className="musicxml-search-match">
                      <strong>{entry.title}</strong>
                      <span className="musicxml-search-meta">{entry.composer}</span>
                      <span className="musicxml-search-meta">ID: {entry.identifier}</span>
                    </div>
                    <button
                      type="button"
                      onClick={() => {
                        void applySearchResult(entry);
                      }}
                      className="secondary-button"
                    >
                      Load
                    </button>
                  </li>
                ))}
              </ul>
            </div>
          )}
          {lookupResult ? (
            <div className="musicxml-results">
              <header className="musicxml-summary">
                <div>
                  <strong>{lookupResult.title}</strong> by {lookupResult.composer}
                </div>
                <div>Voices: {lookupResult.voices.length}</div>
                <div>Catalog size: {lookupResult.catalogSize}</div>
              </header>
              <div className="musicxml-voice-selector">
                <div className="field">
                  <label htmlFor="musicxml-primary-voice">Primary voice</label>
                  <select
                    id="musicxml-primary-voice"
                    value={selectedVoiceId ?? ""}
                    onChange={handlePrimaryVoiceChange}
                  >
                    <option value="" disabled>
                      Select a voice…
                    </option>
                    {lookupResult.voices.map((voice) => (
                      <option key={voice.voiceId} value={voice.voiceId}>
                        {voice.label}
                      </option>
                    ))}
                  </select>
                </div>
                <div className="field">
                  <label htmlFor="musicxml-included-voices">Voices to include</label>
                  <select
                    id="musicxml-included-voices"
                    multiple
                    value={selectedVoiceOptions}
                    onChange={handleIncludedVoicesChange}
                    size={Math.min(8, Math.max(3, lookupResult.voices.length))}
                  >
                    {lookupResult.voices.map((voice) => (
                      <option key={voice.voiceId} value={voice.voiceId}>
                        {voice.label}
                      </option>
                    ))}
                  </select>
                  <p className="musicxml-voice-help">Hold ⌘/Ctrl to select multiple voices.</p>
                </div>
                {primaryVoiceSummary && (
                  <div className="voice-meta">
                    <span>
                      Notes: {primaryVoiceSummary.noteCount} (
                      {primaryVoiceSummary.start.toFixed(2)}s – {primaryVoiceSummary.end.toFixed(2)}s)
                    </span>
                    {primaryVoiceSummary.firstMeasure != null && primaryVoiceSummary.lastMeasure != null && (
                      <span>
                        Measures {primaryVoiceSummary.firstMeasure} – {primaryVoiceSummary.lastMeasure}
                      </span>
                    )}
                  </div>
                )}
              </div>
              <div className="musicxml-config-grid">
                <div className="field">
                  <label htmlFor="musicxml-start-measure">Start measure</label>
                  <input
                    id="musicxml-start-measure"
                    type="number"
                    min={1}
                    value={startMeasureInput}
                    onChange={(event) => setStartMeasureInput(event.target.value)}
                  />
                </div>
                <div className="field">
                  <label htmlFor="musicxml-end-measure">End measure</label>
                  <input
                    id="musicxml-end-measure"
                    type="number"
                    min={1}
                    value={endMeasureInput}
                    onChange={(event) => setEndMeasureInput(event.target.value)}
                  />
                </div>
                <div className="field">
                  <label htmlFor="musicxml-transpose">Transpose (semitones)</label>
                  <input
                    id="musicxml-transpose"
                    type="number"
                    value={transposeInput}
                    onChange={(event) => setTransposeInput(event.target.value)}
                  />
                </div>
                <div className="field">
                  <label htmlFor="musicxml-maxfrets">Max frets</label>
                  <input
                    id="musicxml-maxfrets"
                    type="number"
                    min={6}
                    max={24}
                    value={maxFretsInput}
                    onChange={(event) => setMaxFretsInput(event.target.value)}
                  />
                </div>
                <div className="field">
                  <label htmlFor="musicxml-tuning">Tuning (comma separated)</label>
                  <input
                    id="musicxml-tuning"
                    value={tuningInput}
                    onChange={(event) => setTuningInput(event.target.value)}
                    placeholder="E2,A2,D3,G3,B3,E4"
                  />
                </div>
                <div className="field">
                  <label htmlFor="musicxml-preset">Analysis preset</label>
                  <select
                    id="musicxml-preset"
                    value={preset}
                    onChange={(event) => setPreset(event.target.value as AnalysisPreset)}
                  >
                    {PRESET_OPTIONS.map((option) => (
                      <option key={option.value} value={option.value}>
                        {option.label}
                      </option>
                    ))}
                  </select>
                </div>
                <button
                  type="button"
                  className="primary"
                  onClick={() => {
                    void handleRenderSelection();
                  }}
                  disabled={renderLoading}
                >
                  {renderLoading ? "Rendering voices…" : "Render Selection"}
                </button>
              </div>
            </div>
          ) : (
            <p className="musicxml-placeholder">
              Search for a composer or title, then pick a match to load its MusicXML data.
            </p>
          )}
        </aside>
        <div className="musicxml-pane musicxml-pane--right">
          {viewerHasXml ? (
            <>
              <div className="musicxml-viewer-container">
                <MusicXmlViewer
                  xml={lookupResult?.musicXml ?? null}
                  highlightVoices={selectedVoiceId ? [selectedVoiceId] : undefined}
                  onOsmdReady={handleOsmdReady}
                />
              </div>
              {(renderLoading || renderError) && (
                <div className="musicxml-status-stack">
                  {renderLoading && (
                    <div className="status info">Preparing render data for selected voices…</div>
                  )}
                  {renderError && <div className="status error">{renderError}</div>}
                </div>
              )}
              {primaryVoiceRender ? (
                <div className="musicxml-output">
                  {analysisGroups.length > 0 && (
                    <section className="musicxml-groups-section">
                      <div className="musicxml-groups-header">
                        <h3>
                          Harmonic Groups (
                          {groupingMode === "measure" ? "Grouped by Measure" : "Grouped by Onset"})
                        </h3>
                        <span className="musicxml-groups-meta">
                          {analysis?.preset ?? "Analysis"} • {analysisGroups.length}
                        </span>
                      </div>
                      <ul className="musicxml-group-list">
                        {analysisGroups.map((group, index) => {
                          const isActive = activeGroupIndex === index;
                          const step = analysis?.steps?.[index];
                          const chordVocabulary = group.pitchClasses
                            .map((pc) => formatPitchClassLabel(pc))
                            .join(", ");
                          return (
                            <li key={group.id}>
                              <button
                                type="button"
                                className={`musicxml-group-button${isActive ? " active" : ""}`}
                                onClick={() => focusGroup(index)}
                              >
                                <div className="musicxml-group-info">
                                  <strong>{group.label}</strong>
                                  <span>{chordVocabulary}</span>
                                </div>
                                {step && (
                                  <div className="musicxml-group-analysis">
                                    <span>{step.romanNumeral ?? step.function ?? "—"}</span>
                                    <span>{step.mode}</span>
                                  </div>
                                )}
                              </button>
                            </li>
                          );
                        })}
                      </ul>
                    </section>
                  )}
                  {hasTimeline && (
                    <section>
                      <h3>Selected Voice Piano Roll</h3>
                      <BasicPianoRoll notes={timelineNotes} windowDuration={windowDuration} />
                    </section>
                  )}
                  <section>
                    <div className="musicxml-fretboard-heading">
                      <h3>Fretboards (Tuning: {tuningDisplay.join(" • ")})</h3>
                      {measureFretboardGroups.length > 1 && (
                        <div className="musicxml-measure-tabs">
                          {measureFretboardGroups.map((group) => (
                            <button
                              key={group.id}
                              type="button"
                              className={`musicxml-measure-tab${
                                activeMeasureId === group.id ? " active" : ""
                              }`}
                              onClick={() => {
                                setActiveMeasureId(group.id);
                                const matchedIndex = analysisGroups.findIndex(
                                  (analysisGroup) => analysisGroup.measureNumber === group.measureNumber
                                );
                                if (matchedIndex >= 0) {
                                  setActiveGroupIndex(matchedIndex);
                                }
                              }}
                            >
                              {group.label}
                            </button>
                          ))}
                        </div>
                      )}
                    </div>
                    {measureFretboardGroups.length > 0 ? (
                      activeMeasureGroup ? (
                        <div className="musicxml-measure-fretboards">
                          {activeMeasureGroup.subtitle ? (
                            <p className="musicxml-measure-meta">{activeMeasureGroup.subtitle}</p>
                          ) : null}
                          {activeMeasureGroup.voices.map((voice) => {
                            const overlays =
                              voice.onsets.map((onset) => {
                                const degreeLabelsArray = onset.pitchClasses.map((pc) => {
                                  const normalized = normalizePitchClass(pc);
                                  return (
                                    onset.degreeLabels[normalized] ??
                                    formatPitchClassLabel(normalized)
                                  );
                                });
                                return {
                                  id: `${activeMeasureGroup.id}-${voice.voiceId}-${onset.id}`,
                                  label: onset.label,
                                  pitchClassNumbers: onset.pitchClasses,
                                  pitchClassColorMap: onset.pitchClassColorMap,
                                  degreeLabels: degreeLabelsArray,
                                  color: onset.onsetColor,
                                  maxFret: maxFretsValue,
                                  categorical: false
                                } satisfies FretboardOverlaySet;
                              }) ?? [];

                            return (
                              <div key={voice.voiceId} className="musicxml-measure-voice">
                                <div className="musicxml-measure-voice-header">
                                  <strong>{voice.voiceLabel}</strong>
                                  {voice.subtitle ? <span>{voice.subtitle}</span> : null}
                                </div>
                                {voice.onsets.length > 0 ? (
                                  <>
                                    <FretboardOverlayDiagram
                                      tuning={tuningDisplay}
                                      overlays={overlays}
                                      serverUrl={normalizedServerUrl}
                                    />
                                    <div className="musicxml-onset-grid">
                                      {voice.onsets.map((onset) => (
                                        <div key={onset.id} className="musicxml-onset-card">
                                          <div className="musicxml-onset-header">
                                            <span className="musicxml-onset-label">{onset.label}</span>
                                            <span className="musicxml-onset-time">
                                              {onset.startSeconds.toFixed(2)}s
                                            </span>
                                          </div>
                                          <div className="musicxml-onset-chips">
                                            {onset.pitchClasses.length > 0 ? (
                                              onset.pitchClasses.map((pc, chipIdx) => {
                                                const normalized = normalizePitchClass(pc);
                                                const degree =
                                                  onset.degreeLabels[normalized] ??
                                                  formatPitchClassLabel(normalized);
                                                const noteName = formatPitchClassLabel(normalized);
                                                return (
                                                  <span
                                                    key={`${onset.id}-chip-${chipIdx}-${normalized}`}
                                                    className="musicxml-chip"
                                                    style={{ backgroundColor: onset.onsetColor }}
                                                  >
                                                    <span className="musicxml-chip-degree">{degree}</span>
                                                    <span className="musicxml-chip-note">{noteName}</span>
                                                  </span>
                                                );
                                              })
                                            ) : (
                                              <span className="musicxml-chip musicxml-chip--empty">—</span>
                                            )}
                                          </div>
                                        </div>
                                      ))}
                                    </div>
                                  </>
                                ) : (
                                  <div className="status">
                                    No fretboard voicings available for this voice.
                                  </div>
                                )}
                              </div>
                            );
                          })}
                        </div>
                      ) : (
                        <div className="status">Select a measure to view its fretboard projections.</div>
                      )
                    ) : renderLoading ? (
                      <div className="status info">Preparing fretboard voicings…</div>
                    ) : (
                      <div className="status">No fretboard voicings available for this window.</div>
                    )}
                  </section>
                </div>
              ) : renderLoading ? (
                <div className="musicxml-placeholder">Preparing excerpts for the selected voices…</div>
              ) : (
                <div className="musicxml-placeholder">
                  Select at least one voice and press “Render Selection” to generate visualisations.
                </div>
              )}
            </>
          ) : (
            <div className="musicxml-placeholder">
              {lookupLoading
                ? "Loading MusicXML…"
                : searchResults.length === 0
                  ? "Search for a composer or title to find a score."
                  : "Select a catalog match to preview the score, piano roll, and fretboard projection."}
            </div>
          )}
        </div>
      </div>
    </section>
  );
}
