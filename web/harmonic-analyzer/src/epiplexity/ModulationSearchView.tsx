import { useMemo, useState } from "react";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "../PianoRollView";
import {
  modulationPairToMidiRoll,
  modulationResultToMidiRoll,
} from "./modulationMidiRoll";
import type {
  ModulationBlendResult,
  ModulationBlendSearch,
  PivotReading,
} from "./modulationData";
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

const keyName = (chord: ModulationBlendSearch["source"]): string => {
  const accidental = chord.key.tonic.accidental === "sharp" ? "♯" : chord.key.tonic.accidental === "flat" ? "♭" : "";
  return `${chord.key.tonic.letter}${accidental} ${chord.key.mode.split("-").join(" ")}`;
};

const PivotDiagram = ({ pivot, index }: { pivot: PivotReading; index: 1 | 2 }) => (
  <section className="pivot-diagram" aria-label={`Pivot ${index}: ${pivot.label}`}>
    <p>Pivot {index}</p>
    <strong>{pivot.label}</strong>
    <div>
      <span>
        {keyName(pivot.sourceReading)}
        <b>{pivot.sourceReading.analysis.degree}</b>
        <small>{pivot.sourceReading.analysis.function}</small>
      </span>
      <span aria-hidden="true">≡</span>
      <span>
        {keyName(pivot.targetReading)}
        <b>{pivot.targetReading.analysis.degree}</b>
        <small>{pivot.targetReading.analysis.function}</small>
      </span>
    </div>
  </section>
);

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
  search: ModulationBlendSearch;
  result: ModulationBlendResult;
  bpm: number;
  previousScore: number | null;
  displayIndex: number;
  concealed: boolean;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const roll = useMemo(
    () => modulationResultToMidiRoll(search, result, bpm),
    [bpm, result, search],
  );
  const active = isActiveSequence(playback, result.id);
  const scoreDelta = previousScore == null ? null : result.reservoirScore - previousScore;
  const sequence = concealed
    ? { ...roll.sequence, label: `${search.title}, blind candidate ${displayIndex + 1}` }
    : roll.sequence;
  const fitEdits = result.fits.reduce(
    (sum, fit) => sum + fit.removed.length + fit.inserted.length,
    0,
  );
  const crossings = result.fits.reduce((sum, fit) => sum + fit.crossingCount, 0);

  return (
    <article className="rhythm-result modulation-result" aria-labelledby={`${result.id}-title`}>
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
        Bars 1–2 establish {keyName(search.source)}; bars 3–4 are two distinct dual-key
        pivots; bars 5–6 establish {keyName(search.target)}.
      </p>

      <div className="pivot-diagram-grid">
        <PivotDiagram pivot={result.firstPivot} index={1} />
        <PivotDiagram pivot={result.secondPivot} index={2} />
      </div>

      <section
        className="rhythm-card__piano-roll harmony-piano-roll"
        aria-label={`${search.title}, result ${result.ordinal} modulation roll`}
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
          playLabel={concealed ? `Play blind candidate ${displayIndex + 1}` : "Play this modulation"}
          stopLabel="Stop"
          durationLabel="Comparison"
          sourceDurationLabel={null}
          minPitchRows={18}
        />
      </section>

      <details className="rhythm-card__details">
        <summary>Checked modulation and voice-leading evidence</summary>
        <dl>
          <div><dt>Strategy</dt><dd>{result.strategy}</dd></div>
          <div><dt>Functional readings</dt><dd>4 checked analyses across 2 key contexts</dd></div>
          <div><dt>Voice edits</dt><dd>{fitEdits}</dd></div>
          <div><dt>Crossings</dt><dd>{crossings}</dd></div>
          <div><dt>Doctrine probes</dt><dd>{result.probes.length} typed observations</dd></div>
        </dl>
      </details>
    </article>
  );
};

export const ModulationSearchView = ({
  search,
  playback,
  play,
  stop,
}: {
  search: ModulationBlendSearch;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const [bpm, setBpm] = useState(search.bpm);
  return (
    <section className="rhythm-card rhythm-search modulation-search" aria-labelledby={`${search.id}-title`}>
      <header className="rhythm-card__header">
        <div>
          <p className="rhythm-card__eyebrow">
            {keyName(search.source)} → {keyName(search.target)} · signature distance 1
          </p>
          <h2 id={`${search.id}-title`}>{search.title}</h2>
        </div>
        <span className="rhythm-card__score">{search.results.length} strata</span>
      </header>
      <p className="rhythm-card__description">{search.description}</p>
      <p className="rhythm-search__method">
        Eight empirical strata from all {search.candidatePoolSize} ordered pairs of two distinct
        checked common chords; Pareto frontier {search.frontierSize}.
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
          void play(modulationPairToMidiRoll(search, first, second, bpm))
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
