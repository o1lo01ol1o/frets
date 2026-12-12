import { useMemo, useState } from "react";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "../PianoRollView";
import type { MidiRollPlaybackState, MidiRollSequence } from "../useMidiRollPlayback";
import { formatPercentile, isActiveSequence, sequenceProgress } from "./PlaybackStatus";
import { SearchResultList } from "./SearchResultList";
import type {
  StructuralFrameRole,
  StructuralModulationResult,
  StructuralModulationSearch,
} from "./structuralModulationData";
import {
  structuralPairToMidiRoll,
  structuralResultToMidiRoll,
} from "./structuralModulationMidiRoll";

const GRID_MODE: PianoRollGridMode = "beat-subdivision";
const NO_TRIM: TrimWindow | null = null;
const ignoreTrimChange = (_next: TrimWindow): void => undefined;
const ignoreAction = (): void => undefined;
const ignoreGridMode = (_mode: PianoRollGridMode): void => undefined;
const ignoreToggle = (_value: boolean): void => undefined;

const roleLabel = (role: StructuralFrameRole): string => {
  switch (role.kind) {
    case "source-tonic": return "Source tonic";
    case "neutral": return `${role.sourceDegree} / ${role.targetDegree}`;
    case "turning-point": return `Quantum pivot ${role.targetDegree}`;
    case "consolidation": return `Cadence ${role.targetDegree}`;
    case "target-tonic": return "Target tonic";
  }
};

const StageDiagram = ({ result }: { result: StructuralModulationResult }) => (
  <ol className="structural-stage-diagram" aria-label="Checked Schoenberg modulation stages">
    {result.frames.map((frame, index) => (
      <li key={`${frame.role.kind}-${index}`} data-stage={frame.role.kind}>
        <span>{index + 1}</span>
        <strong>{roleLabel(frame.role)}</strong>
        <small>{frame.expectedSupport.join(" · ")}</small>
      </li>
    ))}
  </ol>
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
  search: StructuralModulationSearch;
  result: StructuralModulationResult;
  bpm: number;
  previousScore: number | null;
  displayIndex: number;
  concealed: boolean;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const roll = useMemo(
    () => structuralResultToMidiRoll(search, result, bpm),
    [bpm, result, search],
  );
  const active = isActiveSequence(playback, result.id);
  const scoreDelta = previousScore == null ? null : result.structuralScore - previousScore;
  const neutralBeats = result.frames.flatMap((frame, index) => frame.role.kind === "neutral" ? [index + 1] : []);
  const turningBeat = result.frames.findIndex(({ role }) => role.kind === "turning-point") + 1;
  const consolidationBeat = result.frames.findIndex(({ role }) => role.kind === "consolidation") + 1;
  const neutralBeatLabel = neutralBeats.length === 1
    ? `beat ${neutralBeats[0]}`
    : `beats ${neutralBeats.join(", ")}`;
  const sequence = concealed
    ? { ...roll.sequence, label: `${search.title}, blind structural candidate ${displayIndex + 1}` }
    : roll.sequence;

  return (
    <article className="rhythm-result modulation-result structural-result" aria-labelledby={`${result.id}-title`}>
      <header className="rhythm-result__header">
        <div>
          <p className="rhythm-result__position">
            {concealed ? `Blind candidate ${displayIndex + 1}` : `Result ${result.ordinal} of ${search.results.length}`}
          </p>
          <h3 id={`${result.id}-title`}>
            {concealed ? "Listen before revealing" : formatPercentile(result.percentile)}
          </h3>
        </div>
        <div className="rhythm-result__scores structural-score-grid" aria-label="Separated candidate measurements">
          {concealed ? <span>Scores hidden</span> : (
            <>
              <span title="Structural reservoir epiplexity">structure ε {result.structuralScore.toFixed(3)}</span>
              <span title="Registered realization reservoir epiplexity">realization ε {result.realizationScore.toFixed(3)}</span>
              <span>fit {result.fitCost.label}</span>
              {scoreDelta != null && <span>Δ structure ε +{scoreDelta.toFixed(3)}</span>}
            </>
          )}
        </div>
      </header>
      <p className="rhythm-result__rank">
        {concealed ? "Candidate rank is hidden. " : `Structural rank ${result.rank} of ${search.candidatePoolSize}. `}
        Beat 1 establishes C; {neutralBeatLabel} prepare neutrally; beat {turningBeat} is
        quantum-derived; beat {consolidationBeat} states the identifying {result.cadence.degrees.join("–")} cadence;
        beat {roll.chordCount} establishes G. Every chord lasts one quarter note, sounds once, and introduces new pitch-class support.
      </p>

      <StageDiagram result={result} />

      <section className="rhythm-card__piano-roll harmony-piano-roll" aria-label={`${search.title}, structural result ${result.ordinal} roll`}>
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
          playLabel={concealed ? `Play blind candidate ${displayIndex + 1}` : "Play checked structural modulation"}
          stopLabel="Stop"
          durationLabel={`${roll.chordCount} quarter-note chords`}
          sourceDurationLabel={null}
          minPitchRows={18}
        />
      </section>

      <details className="rhythm-card__details">
        <summary>Cadence, quantum, and separate score evidence</summary>
        <dl>
          <div><dt>Modulator</dt><dd>x ↦ −x + {result.modulator.translation} · order {result.modulator.order}</dd></div>
          <div><dt>Minimal cadence</dt><dd>{result.cadence.degrees.join("–")} · singleton identifying fiber</dd></div>
          <div><dt>Quantum</dt><dd>{result.quantum.pitchClasses.join(", ")}</dd></div>
          <div><dt>Derived pivots</dt><dd>{result.quantum.pivots.map(({ degree }) => degree).join(", ")}</dd></div>
          <div><dt>Identifying tetrad chain</dt><dd>{result.tetradChain ? result.tetradChain.degrees.join(" → ") : "not applicable to triadic cover"}</dd></div>
          <div><dt>Neutral preparation</dt><dd>{result.neutralLabel}</dd></div>
          <div><dt>Turning point</dt><dd>{result.turningPoint}</dd></div>
          <div><dt>Structural probes</dt><dd>{result.structuralProbes.length}</dd></div>
          <div><dt>Realization probes</dt><dd>{result.realizationProbes.length}</dd></div>
        </dl>
      </details>
    </article>
  );
};

export const StructuralModulationSearchView = ({
  search,
  playback,
  play,
  stop,
}: {
  search: StructuralModulationSearch;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const [bpm, setBpm] = useState(search.bpm);
  return (
    <section className="rhythm-card rhythm-search modulation-search structural-search" aria-labelledby={`${search.id}-title`}>
      <header className="rhythm-card__header">
        <div>
          <p className="rhythm-card__eyebrow">
            C major → G major · {search.results[0].source.arity === "TriadicCover" ? "triadic" : "tetradic"} quantum · minimal {search.results[0].cadence.degrees.join("–")} cadence
          </p>
          <h2 id={`${search.id}-title`}>{search.title}</h2>
        </div>
        <span className="rhythm-card__score">{search.results.length} strata</span>
      </header>
      <p className="rhythm-card__description">{search.description}</p>
      <p className="rhythm-search__method">
        Eight structural-ε strata from all {search.candidatePoolSize} checked stage derivations;
        three-axis Pareto frontier {search.frontierSize}. Realization ε and fit never enter the structural score.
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
        onCompareAdjacent={(first, second) => void play(structuralPairToMidiRoll(search, first, second, bpm))}
        isComparisonActive={(first, second) => isActiveSequence(playback, `${first.id}-versus-${second.id}`)}
        renderResult={(result, context) => (
          <ResultPlayer
            search={search}
            result={result}
            bpm={bpm}
            previousScore={search.results[context.rankedIndex - 1]?.structuralScore ?? null}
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
