import { useMemo, useState } from "react";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "./PianoRollView";
import rawRhythmBlends from "./generated/rhythmBlends.json";
import {
  parseRhythmBlendCollection,
  type RhythmBlendExample,
  type RhythmBlendResult,
} from "./rhythmBlendData";
import {
  rhythmCollectionToMidiRoll,
  rhythmResultToMidiRoll,
} from "./rhythmMidiRoll";
import {
  useMidiRollPlayback,
  type MidiRollPlaybackState,
  type MidiRollSequence,
} from "./useMidiRollPlayback";
import {
  PlaybackNotice,
  formatPercentile,
  isActiveSequence,
  sequenceProgress,
} from "./epiplexity/PlaybackStatus";
import { SearchResultList } from "./epiplexity/SearchResultList";
import "./rhythm-blends.css";

const blendCollection = parseRhythmBlendCollection(rawRhythmBlends as unknown);
const GRID_MODE: PianoRollGridMode = "beat-subdivision";
const NO_TRIM: TrimWindow | null = null;
const ignoreTrimChange = (_next: TrimWindow): void => undefined;
const ignoreAction = (): void => undefined;
const ignoreGridMode = (_mode: PianoRollGridMode): void => undefined;
const ignoreToggle = (_value: boolean): void => undefined;

const formatAffine = (result: RhythmBlendResult): string => {
  const [a11, a12, a21, a22] = result.affine.linear;
  const [b1, b2] = result.affine.translation;
  return `A = [[${a11.label}, ${a12.label}], [${a21.label}, ${a22.label}]], b = [${b1.label}, ${b2.label}]`;
};

const ResultPlayer = ({
  example,
  result,
  bpm,
  previousScore,
  displayIndex,
  concealed,
  playback,
  play,
  stop,
}: {
  example: RhythmBlendExample;
  result: RhythmBlendResult;
  bpm: number;
  previousScore: number | null;
  displayIndex: number;
  concealed: boolean;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const roll = useMemo(
    () => rhythmResultToMidiRoll(example, result, bpm),
    [bpm, example, result],
  );
  const active = isActiveSequence(playback, result.id);
  const scoreDelta = previousScore == null ? null : result.reservoirScore - previousScore;
  const sequence = concealed
    ? { ...roll.sequence, label: `${example.title}, blind candidate ${displayIndex + 1}` }
    : roll.sequence;

  return (
    <article className="rhythm-result" aria-labelledby={`${result.id}-title`}>
      <header className="rhythm-result__header">
        <div>
          <p className="rhythm-result__position">
            {concealed ? `Blind candidate ${displayIndex + 1}` : `Result ${result.ordinal} of ${example.results.length}`}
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
        {concealed ? "Candidate rank is hidden. " : `Candidate rank ${result.rank} of ${example.candidatePoolSize}. `}
        Bars 1–2 repeat the source; bars {roll.transitionBars[0]}–{roll.transitionBars[1]} use distinct path frames {roll.transitionFrameIndices[0] + 1} and {roll.transitionFrameIndices[1] + 1}; bars {roll.barCount - 1}–{roll.barCount} repeat the target.
      </p>

      <section
        className="rhythm-card__piano-roll"
        aria-label={`${example.title}, result ${result.ordinal} MIDI roll`}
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
          playLabel="Play this result"
          stopLabel="Stop"
          durationLabel="Comparison"
          sourceDurationLabel={null}
          minPitchRows={10}
        />
      </section>

      <details className="rhythm-card__details">
        <summary>Affine transformation</summary>
        <dl>
          <div>
            <dt>Exact endpoint cost</dt>
            <dd>{result.fitCost.label}</dd>
          </div>
          <div>
            <dt>Affine map</dt>
            <dd>{formatAffine(result)}</dd>
          </div>
        </dl>
      </details>
    </article>
  );
};

const RhythmSearch = ({
  example,
  playback,
  play,
  stop,
}: {
  example: RhythmBlendExample;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const [bpm, setBpm] = useState(example.bpm);
  const activeResult = example.results.some((result) => isActiveSequence(playback, result.id));

  return (
    <section className="rhythm-card rhythm-search" aria-labelledby={`${example.id}-title`}>
      <header className="rhythm-card__header">
        <div>
          <p className="rhythm-card__eyebrow">{example.tradition}</p>
          <h2 id={`${example.id}-title`}>{example.title}</h2>
        </div>
        <span className="rhythm-card__score">{example.results.length} strata</span>
      </header>

      <p className="rhythm-card__description">{example.description}</p>

      <div className="rhythm-card__endpoints" aria-label="Rhythm endpoints">
        <span>{example.sourceName}</span>
        <span aria-hidden="true">→</span>
        <span>{example.targetName}</span>
      </div>

      <p className="rhythm-search__method">
        Eight equal-count epiplexity strata from {example.candidatePoolSize} phrase-valid affine
        candidates; each stratum contributes its lowest-fit-cost result. The Pareto frontier has
        {" "}{example.frontierSize} {example.frontierSize === 1 ? "candidate" : "candidates"}.
      </p>

      <div className="rhythm-search__controls">
        <div className="rhythm-card__settings">
          <label htmlFor={`${example.id}-bpm`}>Tempo</label>
          <input
            id={`${example.id}-bpm`}
            type="number"
            min={48}
            max={220}
            step={1}
            value={bpm}
            onChange={(event) => {
              const next = Number(event.currentTarget.value);
              if (Number.isFinite(next)) {
                if (activeResult) stop();
                setBpm(Math.max(48, Math.min(220, next)));
              }
            }}
          />
          <span>BPM</span>
        </div>
      </div>

      <SearchResultList
        searchId={example.id}
        searchTitle={example.title}
        results={example.results}
        resultId={(result) => result.id}
        onCollapse={activeResult ? stop : ignoreAction}
        renderResult={(result, context) => (
          <ResultPlayer
            example={example}
            result={result}
            bpm={bpm}
            previousScore={example.results[context.rankedIndex - 1]?.reservoirScore ?? null}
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

const RhythmBlendApp = () => {
  const parsed = useMemo(() => blendCollection, []);
  const { playback, play, stop } = useMidiRollPlayback();

  if (parsed.status === "error") {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Rhythm blend data could not be loaded</h1>
        <p>The generated Haskell boundary failed validation:</p>
        <ul>
          {parsed.errors.map((error) => (
            <li key={error}>{error}</li>
          ))}
        </ul>
        <a href="/">Return to harmonic analyzer</a>
      </main>
    );
  }

  const collectionSequence = rhythmCollectionToMidiRoll(
    parsed.examples.map((example) =>
      rhythmResultToMidiRoll(example, example.results[0], example.bpm),
    ),
  );
  const collectionActive = isActiveSequence(playback, collectionSequence.id);

  return (
    <main className="rhythm-blend-page">
      <header className="rhythm-hero">
        <nav aria-label="Breadcrumb">
          <a href="/">Harmonic analyzer</a>
          <span aria-hidden="true">/</span>
          <span>Rhythm blends</span>
        </nav>
        <nav className="lab-domain-nav" aria-label="Listening domains">
          <a href="/epiplexity/rhythm" aria-current="page">Rhythm</a>
          <a href="/epiplexity">Harmony</a>
          <a href="/epiplexity/modulation">Geometric modulation</a>
          <a href="/epiplexity/structural">Structural modulation</a>
          <a href="/epiplexity/learnable-modulation">Learnable novelty</a>
          <a href="/epiplexity/ten-chord-bo">Ten-chord BO</a>
          <a href="/epiplexity/fixed-cardinality-random">Cardinality random</a>
          <a href="/epiplexity/factorial">Pitch × rhythm</a>
        </nav>
        <p className="rhythm-hero__kicker">Listening for epiplexity</p>
        <h1>Hear eight epiplexity strata for each rhythmic search</h1>
        <p className="rhythm-hero__lede">
          Every result uses six bars: source twice, two distinct interior snapshots at roughly
          one-third and two-thirds of the generated path, then target twice. Results progress
          through approximately uniform empirical epiplexity quantiles so you can listen for
          what the score tracks. A sustained drawbar-organ voice holds each note until its
          generated duration ends.
        </p>
        <div className="rhythm-hero__actions">
          <button
            type="button"
            onClick={() => void play(collectionSequence)}
            disabled={collectionActive}
          >
            Play lowest result from all six
          </button>
          {(playback.status === "opening" || playback.status === "playing") && (
            <button
              type="button"
              className="rhythm-button rhythm-button--stop"
              onClick={stop}
            >
              Stop playback
            </button>
          )}
        </div>
        <p className="rhythm-status" role="status" aria-live="polite">
          <PlaybackNotice playback={playback} />
        </p>
      </header>

      <section className="rhythm-card-grid rhythm-card-grid--midi" aria-label="Rhythm searches">
        {parsed.examples.map((example) => (
          <RhythmSearch
            key={example.id}
            example={example}
            playback={playback}
            play={play}
            stop={stop}
          />
        ))}
      </section>

      <footer className="rhythm-method-note">
        <h2>What is held constant?</h2>
        <p>
          Each result uses the same source, target, tempo, sustained drawbar-organ voice, phrase
          length, and two-source, two-transition, two-target bar form. Haskell sorts all phrase-valid candidates by reservoir
          epiplexity, divides them into eight equal-count strata, and chooses the lowest endpoint
          fit cost inside each stratum. Both ε and fit remain visible so they are not confused.
        </p>
      </footer>
    </main>
  );
};

export default RhythmBlendApp;
