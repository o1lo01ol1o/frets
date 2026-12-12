import { useMemo, useState } from "react";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "../PianoRollView";
import { useMidiRollPlayback, type MidiRollPlaybackState, type MidiRollSequence } from "../useMidiRollPlayback";
import { PlaybackNotice, isActiveSequence, sequenceProgress } from "./PlaybackStatus";
import { SearchResultList } from "./SearchResultList";
import {
  parsedBachDurationWindowCorpus,
  type BachPublishedCandidate,
  type BachWindowPercent,
  type BachWindowResult,
} from "./bachDurationWindowCemData";
import { bachCandidateToMidiRoll } from "./bachDurationWindowCemMidiRoll";
import "../rhythm-blends.css";
import "./epiplexity-lab.css";
import "./bach-duration-window-cem.css";

const GRID_MODE: PianoRollGridMode = "beat-subdivision";
const NO_TRIM: TrimWindow | null = null;
const ignoreTrimChange = (_next: TrimWindow): void => undefined;
const ignoreAction = (): void => undefined;
const ignoreGridMode = (_mode: PianoRollGridMode): void => undefined;
const ignoreToggle = (_value: boolean): void => undefined;
const WINDOW_OPTIONS: readonly BachWindowPercent[] = [50, 100, 150];

const secondsLabel = (seconds: number): string => {
  const minutes = Math.floor(seconds / 60);
  const remainder = seconds - minutes * 60;
  return minutes > 0 ? `${minutes}m ${remainder.toFixed(1)}s` : `${remainder.toFixed(1)}s`;
};

const CandidateRoll = ({
  window,
  candidate,
  displayIndex,
  concealed,
  bpm,
  playback,
  play,
  stop,
}: {
  window: BachWindowResult;
  candidate: BachPublishedCandidate;
  displayIndex: number;
  concealed: boolean;
  bpm: number;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const roll = useMemo(() => bachCandidateToMidiRoll(window, candidate, bpm), [bpm, candidate, window]);
  const active = isActiveSequence(playback, candidate.candidateId);
  const island = window.islands.find((entry) => entry.island === candidate.island);
  const sequence = concealed
    ? { ...roll.sequence, label: `Blind ${window.percent}% Bach continuation ${displayIndex + 1}` }
    : roll.sequence;

  return (
    <article className="rhythm-result bach-cem-result" aria-labelledby={`${candidate.candidateId}-title`}>
      <header className="rhythm-result__header">
        <div>
          <p className="rhythm-result__position">
            {concealed ? `Blind candidate ${displayIndex + 1}` : `${window.percent}% forward · validation selection ${displayIndex + 1}`}
          </p>
          <h3 id={`${candidate.candidateId}-title`}>
            {concealed ? "Listen before revealing" : `Island ${candidate.island + 1} · checkpoint iteration ${candidate.iteration}`}
          </h3>
        </div>
        <div className="rhythm-result__scores learnable-score-grid" aria-label="Guidance, validation, and sealed-test diagnostics">
          {concealed ? <span>Scores hidden</span> : (
            <>
              <span title="Observer seeds 0–7; used for CEM updates">guidance {candidate.guidance.meanLearnableBits.toFixed(3)}</span>
              <span title="Observer seeds 8–15; used for checkpoint selection">validation {candidate.validation.meanLearnableBits.toFixed(3)}</span>
              <span title="Observer seeds 16–23; never used for selection">sealed test {candidate.sealedTest.meanLearnableBits.toFixed(3)}</span>
              <span title="Normalized residual mean square; diagnostic only">test residual {candidate.sealedTest.meanResidualSquare.toFixed(4)}</span>
            </>
          )}
        </div>
      </header>

      <p className="rhythm-result__rank">
        {concealed
          ? "The complete two-measure source is followed by a concealed continuation. Listen before viewing its pitch and rhythm."
          : `The blue prefix is the complete two-measure source. The amber region is an exact ${window.forwardDuration.label}-whole-note continuation with ${candidate.generatedOnsetEvents} generated union-onset events.`}
      </p>

      {concealed ? (
        <section className="bach-cem-blind-player" aria-label={`Blind ${window.percent}% forward candidate ${displayIndex + 1} audio`}>
          <p>2 whole-note source prefix · continuation notation hidden</p>
          <button type="button" onClick={() => void play(sequence)} disabled={active}>
            Play blind candidate {displayIndex + 1}
          </button>
          {active && <button type="button" className="rhythm-button rhythm-button--stop" onClick={stop}>Stop</button>}
        </section>
      ) : (
        <section
          className="rhythm-card__piano-roll bach-cem-piano-roll"
          aria-label={`${window.percent}% Bach forward candidate from island ${candidate.island + 1} piano roll`}
        >
          <PianoRollView
            events={roll.sequence.events}
            totalSeconds={roll.sequence.totalSeconds}
            sourceTotalSeconds={roll.sourceTotalSeconds}
            progress={sequenceProgress(playback, candidate.candidateId)}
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
            playLabel={`Play island ${candidate.island + 1} continuation`}
            stopLabel="Stop"
            durationLabel={`${window.totalDuration.label} whole notes total`}
            sourceDurationLabel="2 whole-note source prefix"
            minPitchRows={28}
          />
        </section>
      )}

      {!concealed && (
        <details className="rhythm-card__details">
          <summary>Optimization and observer details</summary>
          <dl>
            <div><dt>Island mode</dt><dd>{candidate.island + 1} of 8</dd></div>
            <div><dt>Selected checkpoint</dt><dd>iteration {candidate.iteration}</dd></div>
            <div><dt>Island completed</dt><dd>{island?.completedIterations ?? "unknown"} iterations</dd></div>
            <div><dt>Stopping reason</dt><dd>{island?.stopReason === "validation_patience" ? "validation patience" : "maximum iterations"}</dd></div>
            <div><dt>Island archive</dt><dd>{island?.archiveSize.toLocaleString() ?? "unknown"} distinct scores</dd></div>
            <div><dt>Window wall clock</dt><dd>{secondsLabel(window.wallClockSeconds)}</dd></div>
            <div><dt>Relation</dt><dd>{window.relationRows} rows · exact 1/16 grid</dd></div>
            <div><dt>Seed uncertainty</dt><dd>guidance σ {candidate.guidance.stdLearnableBits.toFixed(3)} · validation σ {candidate.validation.stdLearnableBits.toFixed(3)} · test σ {candidate.sealedTest.stdLearnableBits.toFixed(3)}</dd></div>
          </dl>
        </details>
      )}
    </article>
  );
};

const WindowResults = ({
  window,
  bpm,
  playback,
  play,
  stop,
}: {
  window: BachWindowResult;
  bpm: number;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => (
  <section className="rhythm-card rhythm-search bach-cem-search" aria-labelledby="bach-cem-results-title">
    <div className="rhythm-search__header">
      <div>
        <p className="rhythm-search__eyebrow">Eight independent CEM modes</p>
        <h2 id="bach-cem-results-title">{window.percent}% forward window</h2>
        <p>
          Complete source plus {window.forwardDuration.label} whole notes · {window.relationRows} matched rows · {window.rounds} logical generations · {secondsLabel(window.wallClockSeconds)} wall clock.
        </p>
      </div>
    </div>
    <SearchResultList
      key={window.percent}
      searchId={`bach-cem-${window.percent}`}
      searchTitle={`${window.percent}% Bach duration-window CEM`}
      results={window.published}
      resultId={(candidate) => candidate.candidateId}
      onCollapse={stop}
      initiallyBlind
      renderResult={(candidate, context) => (
        <CandidateRoll
          window={window}
          candidate={candidate}
          displayIndex={context.displayIndex}
          concealed={context.concealed}
          bpm={bpm}
          playback={playback}
          play={play}
          stop={stop}
        />
      )}
    />
    <p className="bach-cem-search__source-note">Every roll includes the same fully encoded source score ending at 2 whole notes.</p>
  </section>
);

const BachDurationWindowCemLabApp = () => {
  const parsed = useMemo(() => parsedBachDurationWindowCorpus, []);
  const [percent, setPercent] = useState<BachWindowPercent>(50);
  const [bpm, setBpm] = useState(96);
  const { playback, play, stop } = useMidiRollPlayback();

  if (!parsed.ok) {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Bach duration-window data could not be loaded</h1>
        <p>The generated artifact failed its checked browser boundary:</p>
        <ul>{parsed.errors.map((error) => <li key={error}>{error}</li>)}</ul>
        <a href="/">Return to the harmonic analyzer</a>
      </main>
    );
  }

  const corpus = parsed.value;
  const window = corpus.windows.find((candidate) => candidate.percent === percent) ?? corpus.windows[0]!;

  return (
    <main className="rhythm-blend-page epiplexity-lab bach-cem-lab">
      <header className="rhythm-hero epiplexity-hero bach-cem-hero">
        <nav aria-label="Breadcrumb">
          <a href="/">Harmonic analyzer</a>
          <span aria-hidden="true">/</span>
          <span>Bach CEM continuation lab</span>
        </nav>
        <nav className="lab-domain-nav" aria-label="Listening domains">
          <a href="/epiplexity">Harmony</a>
          <a href="/epiplexity/learnable-modulation">Learnable novelty</a>
          <a href="/epiplexity/bach-cem" aria-current="page">Bach island CEM</a>
          <a href="/epiplexity/bach-generations">Recent Bach generations</a>
          <a href="/epiplexity/bach-v8-zero-rest">Zero-rest cohort</a>
        </nav>
        <div className="rhythm-hero__content">
          <p className="rhythm-hero__eyebrow">Full-source · multimodal · observer-audited</p>
          <h1>Continue Bach across three exact time windows</h1>
          <p>
            Eight independently seeded Gaussian islands search legal voice-addressed continuations. Guidance trains, validation stops and selects, and a sealed observer only audits the published scores.
          </p>
        </div>
      </header>

      <aside className="learnable-method-strip bach-cem-contract" aria-label="Comparison contract">
        <strong>Compare only inside one window</strong>
        <span>8 islands</span><span>256 traces per island</span><span>patience 4</span><span>source duration 2</span><span>grid 1/16</span>
      </aside>

      <section className="rhythm-card bach-cem-controls" aria-labelledby="bach-window-heading">
        <div>
          <p className="rhythm-search__eyebrow">Forward duration</p>
          <h2 id="bach-window-heading">Choose one matched relation</h2>
        </div>
        <fieldset>
          <legend>Forward window as a percentage of the source duration</legend>
          <div className="bach-cem-window-options">
            {WINDOW_OPTIONS.map((option) => (
              <label key={option}>
                <input
                  type="radio"
                  name="bach-forward-window"
                  value={option}
                  checked={percent === option}
                  onChange={() => {
                    stop();
                    setPercent(option);
                  }}
                />
                <span>{option}%</span>
                <small>+{option / 50} whole {option === 50 ? "note" : "notes"}</small>
              </label>
            ))}
          </div>
        </fieldset>
        <label className="rhythm-tempo-control">
          Playback tempo
          <input type="range" min="48" max="160" value={bpm} onChange={(event) => setBpm(Number(event.currentTarget.value))} />
          <span>{bpm} BPM</span>
        </label>
        <p className="rhythm-status" role="status" aria-live="polite"><PlaybackNotice playback={playback} /></p>
      </section>

      <section className="rhythm-card-grid rhythm-card-grid--midi" aria-label="Bach duration-window results">
        <WindowResults window={window} bpm={bpm} playback={playback} play={play} stop={stop} />
      </section>

      <footer className="rhythm-method-note">
        <h2>Reading the experiment</h2>
        <p>
          The full source prefix is included in every relation and every MIDI roll. Sustained states are sampled on the exact 1/16 duration grid. Because 50%, 100%, and 150% windows have different row counts, their raw epiplexity scores are intentionally not compared.
        </p>
      </footer>
    </main>
  );
};

export default BachDurationWindowCemLabApp;
