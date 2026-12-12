import { useMemo, useState } from "react";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "../PianoRollView";
import {
  harmonyPairToMidiRoll,
  harmonyResultToMidiRoll,
} from "./harmonyMidiRoll";
import type {
  HarmonicBlendResult,
  HarmonicBlendSearch,
  KeyContext,
} from "./harmonyData";
import {
  formatPercentile,
  isActiveSequence,
  sequenceProgress,
} from "./PlaybackStatus";
import { SearchResultList } from "./SearchResultList";
import type {
  MidiRollPlaybackState,
  MidiRollSequence,
} from "../useMidiRollPlayback";

const GRID_MODE: PianoRollGridMode = "beat-subdivision";
const NO_TRIM: TrimWindow | null = null;
const ignoreTrimChange = (_next: TrimWindow): void => undefined;
const ignoreAction = (): void => undefined;
const ignoreGridMode = (_mode: PianoRollGridMode): void => undefined;
const ignoreToggle = (_value: boolean): void => undefined;

const NOTE_NAMES = ["C", "C♯", "D", "E♭", "E", "F", "F♯", "G", "A♭", "A", "B♭", "B"] as const;

const noteName = (midi: number): string => {
  const pitchClass = ((midi % 12) + 12) % 12;
  return `${NOTE_NAMES[pitchClass] ?? "?"}${Math.floor(midi / 12) - 1}`;
};

const spellingLabel = (key: KeyContext): string => {
  const accidental =
    key.tonic.accidental === "flat"
      ? "♭"
      : key.tonic.accidental === "sharp"
        ? "♯"
        : key.tonic.accidental === "double-flat"
          ? "𝄫"
          : key.tonic.accidental === "double-sharp"
            ? "𝄪"
            : "";
  return `${key.tonic.letter}${accidental} ${key.mode.split("-").join(" ")}`;
};

const signatureLabel = (key: KeyContext): string => {
  const fifths = key.signature.fifths;
  if (fifths === 0) return "no sharps or flats";
  return `${Math.abs(fifths)} ${fifths > 0 ? "sharp" : "flat"}${Math.abs(fifths) === 1 ? "" : "s"}`;
};

const ResultPlayer = ({
  search,
  result,
  bpm,
  previousScore,
  displayIndex,
  concealed,
  playback,
  play,
  stop,
}: {
  search: HarmonicBlendSearch;
  result: HarmonicBlendResult;
  bpm: number;
  previousScore: number | null;
  displayIndex: number;
  concealed: boolean;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const roll = useMemo(
    () => harmonyResultToMidiRoll(search, result, bpm),
    [bpm, result, search],
  );
  const active = isActiveSequence(playback, result.id);
  const scoreDelta = previousScore == null ? null : result.reservoirScore - previousScore;
  const sequence = concealed
    ? { ...roll.sequence, label: `${search.title}, blind candidate ${displayIndex + 1}` }
    : roll.sequence;

  return (
    <article className="rhythm-result harmony-result" aria-labelledby={`${result.id}-title`}>
      <header className="rhythm-result__header">
        <div>
          <p className="rhythm-result__position">
            {concealed
              ? `Blind candidate ${displayIndex + 1}`
              : `Result ${result.ordinal} of ${search.results.length}`}
          </p>
          <h3 id={`${result.id}-title`}>
            {concealed ? "Listen before revealing" : formatPercentile(result.percentile)}
          </h3>
        </div>
        <div className="rhythm-result__scores" aria-label="Candidate measurements">
          {concealed ? (
            <span>Scores hidden</span>
          ) : (
            <>
              <span title="Reservoir epiplexity score">ε {result.reservoirScore.toFixed(3)}</span>
              <span>fit {result.fitCost.label}</span>
              {scoreDelta != null && <span>Δε +{scoreDelta.toFixed(3)}</span>}
            </>
          )}
        </div>
      </header>

      <p className="rhythm-result__rank">
        {concealed
          ? "Candidate rank is hidden. "
          : `Candidate rank ${result.rank} of ${search.candidatePoolSize}. `}
        Bars 1–2 establish {search.sourceName}; bars 3–4 use path frames 4 and 7;
        bars 5–6 establish {search.targetName}.
      </p>

      <div className="harmony-motion" aria-label="Voice motion evidence">
        {result.fit.matches.map((match) => (
          <span key={match.trajectoryId}>
            v{match.trajectoryId}: {noteName(match.source.midi)} → {noteName(match.target.midi)}
          </span>
        ))}
        {result.fit.removed.map((voice) => (
          <span key={`removed-${voice.id}`}>v{voice.id}: removed</span>
        ))}
        {result.fit.inserted.map((voice) => (
          <span key={`inserted-${voice.trajectoryId}`}>
            v{voice.trajectoryId}: insert {noteName(voice.target.midi)}
          </span>
        ))}
      </div>

      <section
        className="rhythm-card__piano-roll harmony-piano-roll"
        aria-label={`${search.title}, result ${result.ordinal} six-bar MIDI roll`}
      >
        <PianoRollView
          events={roll.sequence.events}
          totalSeconds={roll.sequence.totalSeconds}
          sourceTotalSeconds={roll.sequence.totalSeconds}
          progress={sequenceProgress(playback, result.id)}
          isPlaying={active}
          onPlay={() => void play(sequence)}
          onStop={stop}
          midiDownloadHref={null}
          beatGrid={roll.beatGrid}
          appliedTrimWindow={NO_TRIM}
          pendingTrimWindow={NO_TRIM}
          onPendingTrimWindowChange={ignoreTrimChange}
          onApplyTrimWindow={ignoreAction}
          onResetTrimWindow={ignoreAction}
          gridMode={GRID_MODE}
          onGridModeChange={ignoreGridMode}
          snapToSubdivision={false}
          onSnapToSubdivisionChange={ignoreToggle}
          isApplyingTrim={false}
          showTrimControls={false}
          playLabel={concealed ? `Play blind candidate ${displayIndex + 1}` : "Play this result"}
          stopLabel="Stop"
          durationLabel="Comparison"
          sourceDurationLabel={null}
          minPitchRows={18}
        />
      </section>

      <details className="rhythm-card__details">
        <summary>Arrow, fit, and doctrine evidence</summary>
        <dl>
          <div>
            <dt>Exact displacement</dt>
            <dd>
              global {result.arrow.globalDisplacement}; {result.arrow.voiceDisplacements.length} voice corrections
            </dd>
          </div>
          <div>
            <dt>Edits</dt>
            <dd>{result.fit.removed.length} removed; {result.fit.inserted.length} inserted</dd>
          </div>
          <div>
            <dt>Crossings</dt>
            <dd>{result.fit.crossingCount}</dd>
          </div>
          <div>
            <dt>Doctrine probes</dt>
            <dd>{result.probes.length} typed observations</dd>
          </div>
        </dl>
      </details>
    </article>
  );
};

export const HarmonySearchView = ({
  search,
  playback,
  play,
  stop,
}: {
  search: HarmonicBlendSearch;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const [bpm, setBpm] = useState(search.bpm);

  return (
    <section className="rhythm-card rhythm-search harmony-search" aria-labelledby={`${search.id}-title`}>
      <header className="rhythm-card__header">
        <div>
          <p className="rhythm-card__eyebrow">
            {spellingLabel(search.source.key)} · {signatureLabel(search.source.key)}
          </p>
          <h2 id={`${search.id}-title`}>{search.title}</h2>
        </div>
        <span className="rhythm-card__score">{search.results.length} strata</span>
      </header>
      <p className="rhythm-card__description">{search.description}</p>
      <div className="rhythm-card__endpoints" aria-label="Functional harmony endpoints">
        <span>{search.sourceName} · {search.source.analysis.function}</span>
        <span aria-hidden="true">→</span>
        <span>{search.targetName} · {search.target.analysis.function}</span>
      </div>
      <p className="rhythm-search__method">
        Eight equal-count epiplexity strata from {search.candidatePoolSize} exact displacement
        candidates; the Pareto frontier contains {search.frontierSize}. Chord sizes are
        {search.source.voices.length} → {search.target.voices.length} voices.
      </p>
      <div className="rhythm-search__controls">
        <div className="rhythm-card__settings">
          <label htmlFor={`${search.id}-bpm`}>Tempo</label>
          <input
            id={`${search.id}-bpm`}
            type="number"
            min={40}
            max={220}
            step={1}
            value={bpm}
            onChange={(event) => {
              const next = Number(event.currentTarget.value);
              if (Number.isFinite(next)) {
                stop();
                setBpm(Math.max(40, Math.min(220, next)));
              }
            }}
          />
          <span>BPM</span>
        </div>
      </div>
      <SearchResultList
        searchId={search.id}
        searchTitle={search.title}
        results={search.results}
        resultId={(result) => result.id}
        onCollapse={stop}
        onCompareAdjacent={(first, second) =>
          void play(harmonyPairToMidiRoll(search, first, second, bpm))
        }
        isComparisonActive={(first, second) =>
          isActiveSequence(playback, `${first.id}-versus-${second.id}`)
        }
        renderResult={(result, context) => (
          <ResultPlayer
            search={search}
            result={result}
            bpm={bpm}
            previousScore={search.results[context.rankedIndex - 1]?.reservoirScore ?? null}
            displayIndex={context.displayIndex}
            concealed={context.concealed}
            playback={playback}
            play={play}
            stop={stop}
          />
        )}
      />
    </section>
  );
};
