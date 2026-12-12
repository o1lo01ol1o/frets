import { useMemo, useState } from "react";
import rawCorpus from "../generated/fixedCardinalityRandom.json";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "../PianoRollView";
import { useMidiRollPlayback, type MidiRollPlaybackState, type MidiRollSequence } from "../useMidiRollPlayback";
import { PlaybackNotice, isActiveSequence, sequenceProgress } from "./PlaybackStatus";
import { SearchResultList } from "./SearchResultList";
import {
  parseFixedCardinalityRandomCorpus,
  type FixedCardinalityCohort,
  type FixedCardinalityDiagnostics,
  type FixedCardinalityMetricSummary,
  type FixedCardinalityPrimarySummary,
  type FixedCardinalityResult,
  type FixedCardinalitySize,
} from "./fixedCardinalityRandomData";
import {
  fixedCardinalityPairToMidiRoll,
  fixedCardinalityResultToMidiRoll,
} from "./fixedCardinalityRandomMidiRoll";
import "../rhythm-blends.css";
import "./epiplexity-lab.css";

const parsedCorpus = parseFixedCardinalityRandomCorpus(rawCorpus as unknown);
const PITCH_NAMES = ["C", "C♯", "D", "E♭", "E", "F", "F♯", "G", "A♭", "A", "B♭", "B"] as const;
const GRID_MODE: PianoRollGridMode = "beat-subdivision";
const NO_TRIM: TrimWindow | null = null;
const ignoreTrimChange = (_next: TrimWindow): void => undefined;
const ignoreAction = (): void => undefined;
const ignoreGridMode = (_mode: PianoRollGridMode): void => undefined;
const ignoreToggle = (_value: boolean): void => undefined;

const chordLabel = (pitchClasses: readonly number[]): string =>
  pitchClasses.map((pitchClass) => PITCH_NAMES[pitchClass] ?? String(pitchClass)).join(" · ");

const FixedCardinalityPath = ({
  result,
  cardinality,
  displayIndex,
  rankedIndex,
  concealed,
}: {
  result: FixedCardinalityResult;
  cardinality: number;
  displayIndex: number;
  rankedIndex: number;
  concealed: boolean;
}) => (
  <ol
    className="ten-chord-path"
    aria-label={concealed
      ? `Blind ${cardinality}-note candidate ${displayIndex + 1}, ten chord supports`
      : `Revealed ${cardinality}-note rank ${rankedIndex + 1}, ten chord supports`}
  >
    {result.path.chords.map((chord, index) => (
      <li key={`${result.canonicalPathId}-chord-${index}`}>
        <span className="learnable-path-diagram__index">{index + 1}</span>
        <strong>{chordLabel(chord.pitchClasses)}</strong>
        <small>{cardinality} notes · no tonic implied</small>
      </li>
    ))}
  </ol>
);

const metricLines = (metric: FixedCardinalityMetricSummary, label: string): string =>
  `${label}: cohort ${metric.cohortMean.toFixed(4)}, top-32 ${metric.top32Mean.toFixed(4)}, ` +
  `bottom-32 ${metric.bottom32Mean.toFixed(4)}, average-rank Spearman ${metric.spearmanWithPrimary.toFixed(4)}`;

const primaryLines = (primary: FixedCardinalityPrimarySummary): string =>
  `eight-seed mean learned bits: cohort ${primary.cohortMean.toFixed(4)}, top-32 ${primary.top32Mean.toFixed(4)}, ` +
  `bottom-32 ${primary.bottom32Mean.toFixed(4)}, max ${primary.maximum.toFixed(4)}, min ${primary.minimum.toFixed(4)}`;

const CohortSummaryPanel = ({ cohort }: { cohort: FixedCardinalityCohort }) => {
  const primary = cohort.summary.primaryScore;
  const edge =
    cohort.cardinality === 2
      ? "two-note coverage correlation is small (+0.1022) with negligible top-32 lift; single-pair exact tertian matches are near baseline."
      : cohort.cardinality === 3
        ? "three-note scale coherence is negatively correlated with the score; the high-scoring tail is not more diatonic."
        : "scale, containment, and tertian correlations stay close to zero; there is no consistent or substantial diatonic enrichment in the high-scoring tail.";
  return (
    <section className="fixed-cohort-summary" aria-label={`${cohort.cardinality}-note cohort summary`}>
      <h4>Revealed cohort summary — exactly {cohort.cardinality} notes per chord</h4>
      <p className="fixed-cohort-summary__primary">{primaryLines(primary)}</p>
      <ul className="fixed-cohort-summary__list">
        <li>{metricLines(cohort.summary.coverageRatio, "global scale coverage")}</li>
        <li>{metricLines(cohort.summary.containedChordRatio, "fully contained chords")}</li>
        <li>{metricLines(cohort.summary.tertianMatchRatio, "exact stacked-third matches")}</li>
      </ul>
      <p className="fixed-cohort-summary__edge">{edge}</p>
      <p className="fixed-cohort-summary__scope">
        Values are post-hoc observations of a finite deterministic random cohort; they never entered scoring or
        ranking and are not comparable across cardinalities because binary-output sparsity differs by k.
      </p>
    </section>
  );
};

const OutcomePanel = ({ cohorts }: { cohorts: readonly FixedCardinalityCohort[] }) => (
  <section className="ten-chord-outcome" aria-labelledby="fixed-cardinality-outcome-title">
    <h2 id="fixed-cardinality-outcome-title">Checked outcome, after reveal</h2>
    <p>
      Chord-only epiplexity did <strong>not</strong> consistently discover global diatonic harmony in these finite
      deterministic random cohorts. Two-note cohorts show a small positive scale-coverage correlation
      ({cohorts[0]!.summary.coverageRatio.spearmanWithPrimary.toFixed(4)}) with negligible top-32 lift
      ({cohorts[0]!.summary.coverageRatio.top32Mean.toFixed(4)} vs cohort{" "}
      {cohorts[0]!.summary.coverageRatio.cohortMean.toFixed(4)}). Three-note scale coherence is negatively
      correlated ({cohorts[1]!.summary.coverageRatio.spearmanWithPrimary.toFixed(4)}); the remaining correlations
      stay near zero (four-note {cohorts[2]!.summary.coverageRatio.spearmanWithPrimary.toFixed(4)}, five-note{" "}
      {cohorts[3]!.summary.coverageRatio.spearmanWithPrimary.toFixed(4)}, six-note{" "}
      {cohorts[4]!.summary.coverageRatio.spearmanWithPrimary.toFixed(4)}).
    </p>
    <p>
      No consistent or substantial enrichment appears in the high-scoring tails; small positive descriptive
      differences in individual metrics are not an inferential or musical-quality result. No listener-preference,
      functional, or global-optimum claim is made. Random-only evaluation with post-hoc diagnostics only.
    </p>
  </section>
);

const ResultPlayer = ({
  corpus,
  cohort,
  result,
  displayIndex,
  rankedIndex,
  concealed,
  playback,
  play,
  stop,
}: {
  corpus: Parameters<typeof fixedCardinalityResultToMidiRoll>[0];
  cohort: FixedCardinalityCohort;
  result: FixedCardinalityResult;
  displayIndex: number;
  rankedIndex: number;
  concealed: boolean;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const roll = useMemo(
    () => fixedCardinalityResultToMidiRoll(corpus, cohort.cardinality, result),
    [cohort.cardinality, corpus, result],
  );
  const active = isActiveSequence(playback, roll.sequence.id);
  const sequence = concealed
    ? { ...roll.sequence, label: `Blind ${cohort.cardinality}-note candidate ${displayIndex + 1}` }
    : roll.sequence;
  const previous = cohort.rankedResults[rankedIndex - 1];

  return (
    <article
      className="rhythm-result modulation-result learnable-result ten-chord-result fixed-cardinality-result"
      aria-labelledby={`k${cohort.cardinality}-${result.canonicalPathId}-title`}
    >
      <header className="rhythm-result__header">
        <div>
          <p className="rhythm-result__position">
            {concealed
              ? `Blind ${cohort.cardinality}-note candidate ${displayIndex + 1}`
              : `Cohort rank ${rankedIndex + 1} of ${cohort.rankedResults.length}`}
          </p>
          <h3 id={`k${cohort.cardinality}-${result.canonicalPathId}-title`}>
            {concealed ? "Listen before revealing" : `Primary learned ε ${result.meanLearnableBits.toFixed(6)} bits`}
          </h3>
        </div>
        <div
          className="rhythm-result__scores learnable-score-grid"
          aria-label={concealed ? "Scores hidden" : "Primary score and seed uncertainty"}
        >
          {concealed ? <span>Scores hidden</span> : (
            <>
              <span>primary mean {result.meanLearnableBits.toFixed(6)} bits</span>
              <span>primary seed σ {result.stdLearnableBits.toFixed(6)}</span>
              {previous && <span>drop from prior rank {(previous.meanLearnableBits - result.meanLearnableBits).toFixed(6)}</span>}
            </>
          )}
        </div>
      </header>
      <p className="rhythm-result__rank">
        {concealed
          ? "Rank, score, uncertainty, residual, and post-hoc diatonic diagnostics are hidden."
          : "Random-only deterministic cohort ranked by the primary eight-seed mean; post-hoc diagnostics never rerank."}
        {" "}Each of the ten supports sounds once for one quarter note at {corpus.experiment.bpm} BPM.
      </p>

      <FixedCardinalityPath
        result={result}
        cardinality={cohort.cardinality}
        displayIndex={displayIndex}
        rankedIndex={rankedIndex}
        concealed={concealed}
      />

      <section
        className="rhythm-card__piano-roll harmony-piano-roll"
        aria-label={concealed
          ? `Blind ${cohort.cardinality}-note candidate ${displayIndex + 1} piano roll`
          : `Revealed ${cohort.cardinality}-note rank ${rankedIndex + 1} piano roll`}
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
          playLabel={concealed ? `Play blind ${cohort.cardinality}-note candidate ${displayIndex + 1}` : "Play ten-chord candidate"}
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
          <section aria-label="Post-hoc diatonic diagnostics">
            <h4>Post-hoc diatonic diagnostics</h4>
            <DiatonicDiagnosticLines diagnostics={result.diagnostics} cardinality={cohort.cardinality} />
          </section>
        </div>
      )}
    </article>
  );
};

const DiatonicDiagnosticLines = ({
  diagnostics,
  cardinality,
}: {
  diagnostics: FixedCardinalityDiagnostics;
  cardinality: number;
}) => (
  <p>
    Best global scale covers {diagnostics.coveredNoteCount}/{diagnostics.totalNoteCount} notes
    ({diagnostics.coverageRatio.toFixed(3)}) with {diagnostics.containedChordCount}/10 fully contained chords; best
    stacked-third scale matches {diagnostics.tertianMatchedChordCount}/10 exact {cardinality}-note chords. Tonic
    offsets ({diagnostics.coherenceTonicOffsetFromFirst}, {diagnostics.tertianTonicOffsetFromFirst}) are
    gauge-relative to the first chord's lowest pitch class — no tonic or key claim is implied. Post-hoc only.
  </p>
);

const CohortSection = ({
  corpus,
  cohort,
  summariesRevealed,
  playback,
  play,
  stop,
}: {
  corpus: Parameters<typeof fixedCardinalityResultToMidiRoll>[0];
  cohort: FixedCardinalityCohort;
  summariesRevealed: boolean;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => (
  <section
    className="rhythm-card rhythm-search modulation-search learnable-search ten-chord-arm fixed-cardinality-arm"
    aria-labelledby={`fixed-k${cohort.cardinality}-title`}
  >
    <header className="rhythm-card__header">
      <div>
        <p className="rhythm-card__eyebrow">exactly {cohort.cardinality} distinct pitch classes per chord</p>
        <h2 id={`fixed-k${cohort.cardinality}-title`}>{cohort.cardinality}-note chords</h2>
      </div>
      <span className="rhythm-card__score">512 ranked · top 16 listening</span>
    </header>
    <p className="rhythm-card__description">
      Deterministic random-only cohort; no optimizer, no tonic, and no diatonic proposal coordinate. Post-hoc
      scale-coverage, containment, and stacked-third diagnostics are computed after ranking and never influence it.
    </p>
    <SearchResultList
      searchId={`fixed-k${cohort.cardinality}`}
      searchTitle={`${cohort.cardinality}-note cohort`}
      results={cohort.selectedResults}
      resultId={(result) => result.canonicalPathId}
      initiallyBlind
      onCollapse={stop}
      onCompareAdjacent={(first, second) => void play(fixedCardinalityPairToMidiRoll(corpus, cohort.cardinality, first, second))}
      onStopComparison={stop}
      isComparisonActive={(first, second) => isActiveSequence(playback, `fixed-k${cohort.cardinality}-${first.canonicalPathId}-versus-${second.canonicalPathId}`)}
      renderResult={(result, context) => (
        <ResultPlayer
          corpus={corpus}
          cohort={cohort}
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
    {summariesRevealed && <CohortSummaryPanel cohort={cohort} />}
  </section>
);

const FixedCardinalityRandomLabApp = () => {
  const [summariesRevealed, setSummariesRevealed] = useState(false);
  const parsed = useMemo(() => parsedCorpus, []);
  const { playback, play, stop } = useMidiRollPlayback();

  if (!parsed.ok) {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Fixed-cardinality random data could not be loaded</h1>
        <p>The generated corpus failed its strict browser boundary:</p>
        <ul>{parsed.errors.map((error) => <li key={error}>{error}</li>)}</ul>
        <a href="/epiplexity/ten-chord-bo">Return to the ten-chord BO lab</a>
      </main>
    );
  }

  const corpus = parsed.value;
  return (
    <main className="rhythm-blend-page epiplexity-lab learnable-lab ten-chord-lab fixed-cardinality-lab">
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
          <a href="/epiplexity/ten-chord-bo">Ten-chord BO</a>
          <a href="/epiplexity/fixed-cardinality-random" aria-current="page">Cardinality random</a>
          <a href="/epiplexity/factorial">Pitch × rhythm</a>
        </nav>
        <p className="rhythm-hero__kicker">random-only cohorts · post-hoc diatonicity probe · blind listening</p>
        <h1>Does chord-only epiplexity discover diatonic harmony?</h1>
        <p className="rhythm-hero__lede">
          Five separate deterministic random cohorts hold every chord at exactly two, three, four, five, or six
          distinct pitch classes. The score sees only chord continuation; nothing about scales, tonics, functions,
          or stacked thirds enters generation, scoring, or ranking. Post-hoc diatonic diagnostics are revealed only
          after you listen and the checked outcome panel is revealed below.
        </p>
        <p className="rhythm-status" role="status" aria-live="polite"><PlaybackNotice playback={playback} /></p>
      </header>

      <aside className="learnable-method-strip ten-chord-contract" aria-label="Random-only experiment contract">
        <strong>Deterministic random only</strong>
        <span>5 cohorts × 512</span><span>no BO</span><span>96 samples</span><span>25 → 12 relation</span>
        <span>post-hoc diagnostics</span><span>no tonic</span><span>no objective weight</span>
      </aside>

      <section className="rhythm-card-grid rhythm-card-grid--midi ten-chord-arms fixed-cardinality-cohorts" aria-label="Fixed-cardinality cohorts">
        {corpus.cohorts.map((cohort) => (
          <div className="fixed-cardinality-cohort" key={cohort.cardinality}>
            <CohortSection
              corpus={corpus}
              cohort={cohort}
              summariesRevealed={summariesRevealed}
              playback={playback}
              play={play}
              stop={stop}
            />
            {!summariesRevealed && (
              <button
                type="button"
                className="lab-button fixed-cohort-reveal"
                onClick={() => setSummariesRevealed(true)}
              >
                Reveal all cohort summaries
              </button>
            )}
          </div>
        ))}
      </section>

      {summariesRevealed && <OutcomePanel cohorts={corpus.cohorts} />}

      <footer className="rhythm-method-note">
        <h2>Scope, honesty, and provenance</h2>
        <p>
          This is a finite, deterministic, random-only study of 2,560 ten-chord paths. Scores are observer-relative
          spectral measurements of a fixed 25→12 chord-continuation relation — not evidence of musical quality,
          listener preference, function, tonality, or optimality. Diatonic diagnostics are post-hoc and
          gauge-relative; no absolute tonic is ever asserted. Academic-use-only provenance: {corpus.provenance.license}.
          The independent Haskell implementation pins the cited reference commit, but this browser makes no
          commercial-use claim.
        </p>
      </footer>
    </main>
  );
};

export default FixedCardinalityRandomLabApp;
