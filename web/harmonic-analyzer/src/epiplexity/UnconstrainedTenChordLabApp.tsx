import { useMemo } from "react";
import rawCorpus from "../generated/unconstrainedTenChordBO.json";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "../PianoRollView";
import { useMidiRollPlayback, type MidiRollPlaybackState, type MidiRollSequence } from "../useMidiRollPlayback";
import { PlaybackNotice, isActiveSequence, sequenceProgress } from "./PlaybackStatus";
import { SearchResultList } from "./SearchResultList";
import {
  parseUnconstrainedTenChordCorpus,
  type TenChordArm,
  type TenChordArmKind,
  type TenChordResult,
  type UnconstrainedTenChordCorpus,
} from "./unconstrainedTenChordData";
import {
  unconstrainedTenChordPairToMidiRoll,
  unconstrainedTenChordResultToMidiRoll,
} from "./unconstrainedTenChordMidiRoll";
import "../rhythm-blends.css";
import "./epiplexity-lab.css";

const parsedCorpus = parseUnconstrainedTenChordCorpus(rawCorpus as unknown);
const PITCH_NAMES = ["C", "C♯", "D", "E♭", "E", "F", "F♯", "G", "A♭", "A", "B♭", "B"] as const;
const GRID_MODE: PianoRollGridMode = "beat-subdivision";
const NO_TRIM: TrimWindow | null = null;
const ignoreTrimChange = (_next: TrimWindow): void => undefined;
const ignoreAction = (): void => undefined;
const ignoreGridMode = (_mode: PianoRollGridMode): void => undefined;
const ignoreToggle = (_value: boolean): void => undefined;

const armLabel = (kind: TenChordArmKind): string =>
  kind === "bayesian-optimization" ? "Bayesian optimization arm" : "Equal-budget random arm";
const chordLabel = (pitchClasses: readonly number[]): string =>
  pitchClasses.map((pitchClass) => PITCH_NAMES[pitchClass] ?? String(pitchClass)).join(" · ");

const TenChordPath = ({
  result,
  displayIndex,
  rankedIndex,
  concealed,
}: {
  result: TenChordResult;
  displayIndex: number;
  rankedIndex: number;
  concealed: boolean;
}) => (
  <ol
    className="ten-chord-path"
    aria-label={concealed
      ? `Blind candidate ${displayIndex + 1}, ten chord supports`
      : `Revealed arm rank ${rankedIndex + 1}, ten chord supports`}
  >
    {result.path.chords.map((chord, index) => (
      <li key={`${result.canonicalPathId}-chord-${index}`}>
        <span className="learnable-path-diagram__index">{index + 1}</span>
        <strong>{chordLabel(chord.pitchClasses)}</strong>
        <small>{chord.cardinality}-note support</small>
      </li>
    ))}
  </ol>
);

const ResultPlayer = ({
  corpus,
  arm,
  result,
  displayIndex,
  rankedIndex,
  concealed,
  playback,
  play,
  stop,
}: {
  corpus: UnconstrainedTenChordCorpus;
  arm: TenChordArm;
  result: TenChordResult;
  displayIndex: number;
  rankedIndex: number;
  concealed: boolean;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const roll = useMemo(
    () => unconstrainedTenChordResultToMidiRoll(corpus, arm.kind, result),
    [arm.kind, corpus, result],
  );
  const active = isActiveSequence(playback, roll.sequence.id);
  const sequence = concealed
    ? { ...roll.sequence, label: `Blind ten-chord candidate ${displayIndex + 1}` }
    : roll.sequence;
  const previous = arm.results[rankedIndex - 1];

  return (
    <article className="rhythm-result modulation-result learnable-result ten-chord-result" aria-labelledby={`${arm.kind}-${result.canonicalPathId}-title`}>
      <header className="rhythm-result__header">
        <div>
          <p className="rhythm-result__position">
            {concealed ? `Blind candidate ${displayIndex + 1}` : `Arm rank ${rankedIndex + 1} of ${arm.results.length}`}
          </p>
          <h3 id={`${arm.kind}-${result.canonicalPathId}-title`}>
            {concealed ? "Listen before revealing" : `Primary learned ε ${result.meanLearnableBits.toFixed(6)} bits`}
          </h3>
        </div>
        <div className="rhythm-result__scores learnable-score-grid" aria-label={concealed ? "Scores hidden" : "Primary score and seed uncertainty"}>
          {concealed ? <span>Scores hidden</span> : (
            <>
              <span>primary mean {result.meanLearnableBits.toFixed(6)} bits</span>
              <span>primary seed σ {result.stdLearnableBits.toFixed(6)}</span>
              {previous && <span>drop from prior arm rank {(previous.meanLearnableBits - result.meanLearnableBits).toFixed(6)}</span>}
            </>
          )}
        </div>
      </header>
      <p className="rhythm-result__rank">
        {concealed
          ? "Rank, optimizer coordinates, scores, uncertainty, residual, and held-out diagnostics are hidden."
          : "Ranked only by the primary eight-seed mean; held-out values and residuals never rerank candidates."}
        {" "}Each listed support sounds once for one quarter note at {corpus.experiment.bpm} BPM.
      </p>

      <TenChordPath
        result={result}
        displayIndex={displayIndex}
        rankedIndex={rankedIndex}
        concealed={concealed}
      />

      <section
        className="rhythm-card__piano-roll harmony-piano-roll"
        aria-label={concealed ? `Blind ten-chord candidate ${displayIndex + 1} piano roll` : `Revealed ten-chord arm rank ${rankedIndex + 1} piano roll`}
      >
        <PianoRollView
          events={roll.sequence.events}
          totalSeconds={roll.sequence.totalSeconds}
          sourceTotalSeconds={roll.sequence.totalSeconds}
          progress={sequenceProgress(playback, roll.sequence.id)}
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
          playLabel={concealed ? `Play blind candidate ${displayIndex + 1}` : "Play ten-chord candidate"}
          stopLabel="Stop"
          durationLabel="10 quarter-note chords"
          sourceDurationLabel={null}
          minPitchRows={18}
        />
      </section>

      {!concealed && (
        <div className="ten-chord-diagnostics">
          <section aria-label="Primary uncertainty diagnostic">
            <h4>Primary uncertainty</h4>
            <p>Eight seeds 0–7 · σ {result.stdLearnableBits.toFixed(6)} bits.</p>
          </section>
          <section aria-label="Primary residual diagnostic">
            <h4>Primary residual</h4>
            <p>MSE {result.meanResidualSquare.toFixed(6)} · diagnostic only.</p>
          </section>
          <section aria-label="Held-out diagnostic">
            <h4>Held-out seeds 100–107</h4>
            <p>
              Mean {result.heldOut.meanLearnableBits.toFixed(6)} bits · σ {result.heldOut.stdLearnableBits.toFixed(6)} ·
              residual MSE {result.heldOut.meanResidualSquare.toFixed(6)}. These values do not rerank.
            </p>
          </section>
          <details className="rhythm-card__details">
            <summary>Optimizer coordinates (optional; not harmonic claims)</summary>
            <p>
              These latent diatonic chart values are surrogate optimizer coordinates only. They do not assign an
              absolute tonic, functional analysis, endpoint, or listening score.
            </p>
            <ol className="ten-chord-latent-list" aria-label="Optimizer-coordinate steps">
              {result.latentAnalysis.steps.map((step, index) => (
                <li key={`${result.canonicalPathId}-latent-${index}`}>
                  Chord {index + 1}: relative tonic offset {step.tonicOffsetFromFirst}, motion {step.tonicMotionFromPrevious},
                  mode coordinate {step.modeRotation}, degree coordinate {step.degree}, stack {step.stackSize},
                  local residual distance {step.emissionDistance}
                </li>
              ))}
            </ol>
            <p>Optimizer chart path cost: {result.latentAnalysis.cost}.</p>
          </details>
        </div>
      )}
    </article>
  );
};

const ArmResults = ({
  corpus,
  arm,
  playback,
  play,
  stop,
}: {
  corpus: UnconstrainedTenChordCorpus;
  arm: TenChordArm;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => (
  <section className="rhythm-card rhythm-search modulation-search learnable-search ten-chord-arm" aria-labelledby={`${arm.kind}-title`}>
    <header className="rhythm-card__header">
      <div>
        <p className="rhythm-card__eyebrow">256 evaluations · same 64-candidate initial design</p>
        <h2 id={`${arm.kind}-title`}>{armLabel(arm.kind)}</h2>
      </div>
      <span className="rhythm-card__score">16 finalists</span>
    </header>
    <p className="rhythm-card__description">
      Finalists descend by the primary eight-seed learned-ε mean. Default blind order conceals rank, scores,
      optimizer coordinates, uncertainty, residuals, and held-out diagnostics until reveal.
    </p>
    <SearchResultList
      searchId={`ten-chord-${arm.kind}`}
      searchTitle={armLabel(arm.kind)}
      results={arm.results}
      resultId={(result) => result.canonicalPathId}
      initiallyBlind
      onCollapse={stop}
      onCompareAdjacent={(first, second) => void play(unconstrainedTenChordPairToMidiRoll(corpus, arm.kind, first, second))}
      onStopComparison={stop}
      isComparisonActive={(first, second) => isActiveSequence(playback, `${arm.kind}-${first.canonicalPathId}-versus-${second.canonicalPathId}`)}
      renderResult={(result, context) => (
        <ResultPlayer
          corpus={corpus}
          arm={arm}
          result={result}
          displayIndex={context.displayIndex}
          rankedIndex={context.rankedIndex}
          concealed={context.concealed}
          playback={playback}
          play={play}
          stop={stop}
        />
      )}
    />
  </section>
);

const UnconstrainedTenChordLabApp = () => {
  const parsed = useMemo(() => parsedCorpus, []);
  const { playback, play, stop } = useMidiRollPlayback();

  if (!parsed.ok) {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Ten-chord BO data could not be loaded</h1>
        <p>The generated corpus failed its strict browser boundary:</p>
        <ul>{parsed.errors.map((error) => <li key={error}>{error}</li>)}</ul>
        <a href="/epiplexity/learnable-modulation">Return to the six-chord lab</a>
      </main>
    );
  }

  const corpus = parsed.value;
  return (
    <main className="rhythm-blend-page epiplexity-lab learnable-lab ten-chord-lab">
      <header className="rhythm-hero epiplexity-hero modulation-hero learnable-hero ten-chord-hero">
        <nav aria-label="Breadcrumb">
          <a href="/">Harmonic analyzer</a><span aria-hidden="true">/</span><span>Epiplexity listening lab</span>
        </nav>
        <nav className="lab-domain-nav" aria-label="Listening domains">
          <a href="/epiplexity/rhythm">Rhythm</a>
          <a href="/epiplexity">Harmony</a>
          <a href="/epiplexity/modulation">Geometric modulation</a>
          <a href="/epiplexity/structural">Structural modulation</a>
          <a href="/epiplexity/learnable-modulation">Learnable novelty</a>
          <a href="/epiplexity/ten-chord-bo" aria-current="page">Ten-chord BO</a>
          <a href="/epiplexity/fixed-cardinality-random">Cardinality random</a>
          <a href="/epiplexity/factorial">Pitch × rhythm</a>
        </nav>
        <p className="rhythm-hero__kicker">ten-chord paths · finite-cohort optimizer study · blind listening</p>
        <h1>Compare Bayesian search with equal-budget random</h1>
        <p className="rhythm-hero__lede">
          This separate lab listens to unconstrained ten-chord pitch-class paths. There is no fixed tonic,
          no fixed endpoints, no functional objective, and no quantum objective. The diatonic chart is only a
          surrogate coordinate system for optimization.
        </p>
        <p className="rhythm-status" role="status" aria-live="polite"><PlaybackNotice playback={playback} /></p>
      </header>

      <aside className="learnable-method-strip ten-chord-contract" aria-label="Finite experiment contract">
        <strong>Finite experiment only</strong>
        <span>1,024 proposals</span><span>64 shared initial</span><span>256 evaluations per arm</span>
        <span>96 samples</span><span>25 → 12 relation</span><span>129 optimizer features</span>
      </aside>

      <section className="ten-chord-outcome" aria-labelledby="ten-chord-outcome-title">
        <h2 id="ten-chord-outcome-title">Checked outcome, before listening</h2>
        <p>
          BO did not beat equal-budget random: 13.610051279826006 vs 13.610795926370967 bits.
          The initial rank correlation was modest: 0.26176470588235295.
        </p>
        <p>
          These 25→12 values are incomparable with the six-chord 62-output baseline. The finite 1,024-proposal
          cohort and 256-evaluation budgets support no global-optimum claim and no listener-quality claim.
        </p>
      </section>

      <section className="rhythm-card-grid rhythm-card-grid--midi ten-chord-arms" aria-label="Ten-chord search arms">
        {corpus.arms.map((arm) => (
          <ArmResults key={arm.kind} corpus={corpus} arm={arm} playback={playback} play={play} stop={stop} />
        ))}
      </section>

      <footer className="rhythm-method-note">
        <h2>Scope and provenance</h2>
        <p>
          Academic-use-only provenance: {corpus.provenance.license}. The independent Haskell implementation pins
          the cited reference commit, but this browser makes no commercial-use claim. Scores are observer-relative
          spectral measurements—not evidence of musical quality, listener preference, function, or optimality.
        </p>
      </footer>
    </main>
  );
};

export default UnconstrainedTenChordLabApp;
