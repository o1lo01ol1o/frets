import { useMemo, useState } from "react";
import rawLearnableCorpus from "../generated/learnableModulations.json";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "../PianoRollView";
import { useMidiRollPlayback, type MidiRollPlaybackState, type MidiRollSequence } from "../useMidiRollPlayback";
import { PlaybackNotice, isActiveSequence, sequenceProgress } from "./PlaybackStatus";
import { SearchResultList } from "./SearchResultList";
import {
  parseLearnableModulationCorpus,
  type LearnableModulationCorpus,
  type LearnableModulationResult,
  type LearnableOriginKind,
} from "./learnableModulationData";
import { learnablePairToMidiRoll, learnableResultToMidiRoll } from "./learnableModulationMidiRoll";
import "../rhythm-blends.css";
import "./epiplexity-lab.css";

const parsedCorpus = parseLearnableModulationCorpus(rawLearnableCorpus as unknown);
const GRID_MODE: PianoRollGridMode = "beat-subdivision";
const NO_TRIM: TrimWindow | null = null;
const ignoreTrimChange = (_next: TrimWindow): void => undefined;
const ignoreAction = (): void => undefined;
const ignoreGridMode = (_mode: PianoRollGridMode): void => undefined;
const ignoreToggle = (_value: boolean): void => undefined;
const PITCH_NAMES = ["C", "C♯", "D", "E♭", "E", "F", "F♯", "G", "A♭", "A", "B♭", "B"] as const;

const originLabel = (kind: LearnableOriginKind): string => {
  switch (kind) {
    case "canonical-generated": return "permissive canonical sample";
    case "checked-triadic-quantum-baseline": return "checked triadic quantum baseline";
    case "checked-tetradic-quantum-baseline": return "checked tetradic quantum baseline";
    case "chromatic-random-control": return "chromatic random control";
    case "circle-of-fifths-control": return "circle-of-fifths control";
    case "sequential-transposition-control": return "sequential transposition control";
    case "elaborate-rule-control": return "elaborate rule control";
  }
};

const chordLabel = (pitchClasses: readonly number[]): string =>
  pitchClasses.map((pitchClass) => PITCH_NAMES[pitchClass] ?? String(pitchClass)).join(" · ");
const degreeLabel = (degree: string): string => degree.replace(/^Degree/, "");

const PathDiagram = ({ result }: { result: LearnableModulationResult }) => (
  <ol className="learnable-path-diagram" aria-label="Six-chord pitch-class path and exact quantum evidence">
    {result.path.chords.map((chord, index) => {
      const nextTransition = result.path.transitions[index];
      return (
        <li key={`${result.id}-chord-${index}`}>
          <span className="learnable-path-diagram__index">{index + 1}</span>
          <strong>{chordLabel(chord.pitchClasses)}</strong>
          <small>{chord.cardinality}-note support</small>
          {nextTransition && (
            <span className={nextTransition.quantumAssociationCount > 0 ? "learnable-path-diagram__edge learnable-path-diagram__edge--supported" : "learnable-path-diagram__edge"}>
              {nextTransition.quantumAssociationCount > 0
                ? `${nextTransition.quantumAssociationCount} exact ${nextTransition.quantumAssociationCount === 1 ? "witness" : "witnesses"}`
                : "no exact quantum"}
            </span>
          )}
        </li>
      );
    })}
  </ol>
);

const ResultPlayer = ({
  corpus,
  result,
  bpm,
  previousScore,
  displayIndex,
  concealed,
  playback,
  play,
  stop,
}: {
  corpus: LearnableModulationCorpus;
  result: LearnableModulationResult;
  bpm: number;
  previousScore: number | null;
  displayIndex: number;
  concealed: boolean;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const roll = useMemo(() => learnableResultToMidiRoll(corpus, result, bpm), [bpm, corpus, result]);
  const active = isActiveSequence(playback, result.id);
  const scoreDrop = previousScore == null ? null : previousScore - result.meanLearnableBits;
  const associationCount = result.path.transitions.reduce((sum, transition) => sum + transition.quantumAssociationCount, 0);
  const supportedEdges = result.path.transitions.filter((transition) => transition.quantumAssociationCount > 0).length;
  const sequence = concealed
    ? { ...roll.sequence, label: `Blind learnable-modulation candidate ${displayIndex + 1}` }
    : roll.sequence;

  return (
    <article className="rhythm-result modulation-result learnable-result" aria-labelledby={`${result.id}-title`}>
      <header className="rhythm-result__header">
        <div>
          <p className="rhythm-result__position">
            {concealed ? `Blind candidate ${displayIndex + 1}` : `Selection ${result.ordinal} of ${corpus.results.length}`}
          </p>
          <h3 id={`${result.id}-title`}>
            {concealed ? "Listen before revealing" : `Rank ${result.rank} · ${originLabel(result.origin.kind)}`}
          </h3>
        </div>
        <div className="rhythm-result__scores learnable-score-grid" aria-label="Learnable-novelty estimate and diagnostics">
          {concealed ? <span>Scores hidden</span> : (
            <>
              <span title="Mean spectral epiplexity across eight frozen reservoirs">learned ε {result.meanLearnableBits.toFixed(3)} bits</span>
              <span title="Population standard deviation across observer seeds">seed σ {result.stdLearnableBits.toFixed(3)}</span>
              <span title="Normalized residual mean square; diagnostic only">residual MSE {result.meanResidualSquare.toFixed(4)}</span>
              {scoreDrop != null && <span>drop from prior stratum {scoreDrop.toFixed(3)}</span>}
            </>
          )}
        </div>
      </header>
      <p className="rhythm-result__rank">
        {concealed ? "Rank and provenance are hidden. " : `Rank ${result.rank} of ${corpus.candidatePoolSize}; ${(result.percentile * 100).toFixed(1)}% down the descending cohort. `}
        Six exact pitch-class supports play once each for one quarter note. Optional quantum evidence labels the transition but never gates admission.
      </p>

      <PathDiagram result={result} />

      <section
        className="rhythm-card__piano-roll harmony-piano-roll"
        aria-label={concealed
          ? `Blind learnable modulation candidate ${displayIndex + 1} piano roll`
          : `Learnable modulation selection ${result.ordinal} piano roll`}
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
          playLabel={concealed ? `Play blind candidate ${displayIndex + 1}` : "Play six-chord candidate"}
          stopLabel="Stop"
          durationLabel="6 quarter-note chords"
          sourceDurationLabel={null}
          minPitchRows={18}
        />
      </section>

      {!concealed && (
        <details className="rhythm-card__details">
          <summary>Observer, relation, and optional explanation evidence</summary>
        <dl>
          <div><dt>Candidate origin</dt><dd>{originLabel(result.origin.kind)}</dd></div>
          <div><dt>Canonical index</dt><dd>{result.origin.candidateIndex?.toString() ?? "labelled theory/control fixture"}</dd></div>
          <div><dt>Exact quantum evidence</dt><dd>{associationCount} witnesses on {supportedEdges} of 5 edges</dd></div>
          <div><dt>Observer ensemble</dt><dd>{result.ensemble.length} fixed seeds · width 24 · ridge 0.1</dd></div>
          <div><dt>Learned model structure</dt><dd>{result.meanLearnableBits.toFixed(4)} ± {result.stdLearnableBits.toFixed(4)} bits</dd></div>
          <div><dt>Unlearned residual</dt><dd>MSE {result.meanResidualSquare.toFixed(5)} · shown, never added to ε</dd></div>
        </dl>
        {associationCount > 0 && (
          <ul className="learnable-association-list" aria-label="Exact quantum associations">
            {result.path.transitions.flatMap((transition, transitionIndex) =>
              transition.quantumAssociations.map((association, associationIndex) => (
                <li key={`${transitionIndex}-${associationIndex}`}>
                  Edge {transitionIndex + 1}→{transitionIndex + 2}: {degreeLabel(association.sourceDegree)} to {degreeLabel(association.targetPivotDegree)},
                  {" "}{association.affine.orientation === "reversing" ? "−x" : "x"} + {association.affine.translation},
                  quantum {association.quantumPitchClasses.join(" · ")}
                </li>
              )),
            )}
          </ul>
        )}
        </details>
      )}
    </article>
  );
};

const LearnableSearch = ({
  corpus,
  playback,
  play,
  stop,
}: {
  corpus: LearnableModulationCorpus;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const [bpm, setBpm] = useState(corpus.experiment.bpm);
  return (
    <section className="rhythm-card rhythm-search modulation-search learnable-search" aria-labelledby="learnable-search-title">
      <header className="rhythm-card__header">
        <div>
          <p className="rhythm-card__eyebrow">permissive six-chord paths · fixed 48-row relation · T12 orbit</p>
          <h2 id="learnable-search-title">Reusable local harmonic continuation</h2>
        </div>
        <span className="rhythm-card__score">{corpus.results.length} listening strata</span>
      </header>
      <p className="rhythm-card__description">
        The frozen observer learns next-chord support and exact explanation summaries from the previous two chords.
        Ranking maximizes learned reusable structure; it does not reward unexplained residual surprise.
      </p>
      <p className="rhythm-search__method">
        {corpus.candidatePoolSize} equally budgeted candidates · 48 samples each · eight identical seeds per candidate.
        Results 1–8 expose the top ranks; the remaining selections sample rank 16 through rank 128 as controls.
      </p>
      <div className="rhythm-search__controls">
        <div className="rhythm-card__settings">
          <label htmlFor="learnable-bpm">Tempo</label>
          <input
            id="learnable-bpm"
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
        searchId="learnable-modulation"
        searchTitle="Learnable modulation"
        results={corpus.results}
        resultId={(result) => result.id}
        onCollapse={stop}
        onCompareAdjacent={(first, second) => void play(learnablePairToMidiRoll(corpus, first, second, bpm))}
        isComparisonActive={(first, second) => isActiveSequence(playback, `${first.id}-versus-${second.id}`)}
        renderResult={(result, context) => (
          <ResultPlayer
            corpus={corpus}
            result={result}
            bpm={bpm}
            previousScore={corpus.results[context.rankedIndex - 1]?.meanLearnableBits ?? null}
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

const LearnableModulationLabApp = () => {
  const parsed = useMemo(() => parsedCorpus, []);
  const { playback, play, stop } = useMidiRollPlayback();

  if (!parsed.ok) {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Learnable modulation data could not be loaded</h1>
        <p>The generated corpus failed its checked browser boundary:</p>
        <ul>{parsed.errors.map((error) => <li key={error}>{error}</li>)}</ul>
        <a href="/epiplexity/structural">Return to structural modulation</a>
      </main>
    );
  }

  const corpus = parsed.value;
  const highest = learnableResultToMidiRoll(corpus, corpus.results[0]!, corpus.experiment.bpm).sequence;
  const highestActive = isActiveSequence(playback, highest.id);

  return (
    <main className="rhythm-blend-page epiplexity-lab learnable-lab">
      <header className="rhythm-hero epiplexity-hero modulation-hero learnable-hero">
        <nav aria-label="Breadcrumb">
          <a href="/">Harmonic analyzer</a>
          <span aria-hidden="true">/</span>
          <span>Epiplexity listening lab</span>
        </nav>
        <nav className="lab-domain-nav" aria-label="Listening domains">
          <a href="/epiplexity/rhythm">Rhythm</a>
          <a href="/epiplexity">Harmony</a>
          <a href="/epiplexity/modulation">Geometric modulation</a>
          <a href="/epiplexity/structural">Structural modulation</a>
          <a href="/epiplexity/learnable-modulation" aria-current="page">Learnable novelty</a>
          <a href="/epiplexity/ten-chord-bo">Ten-chord BO</a>
          <a href="/epiplexity/fixed-cardinality-random">Cardinality random</a>
          <a href="/epiplexity/factorial">Pitch × rhythm</a>
        </nav>
        <p className="rhythm-hero__kicker">Learnable novelty · permissive paths · optional exact evidence</p>
        <h1>Hear harmonic surprise that a fixed observer can learn</h1>
        <p className="rhythm-hero__lede">
          Every candidate gets the same local prediction task, 48 transposition-augmented observations,
          and eight frozen reservoirs. Epiplexity counts reusable learned directions. Random or observer-bounded
          information remains a displayed residual—not a hidden bonus. Checked Mazzola paths are labelled baselines,
          while unsupported transitions remain valid musical data.
        </p>
        <div className="rhythm-hero__actions">
          <button type="button" onClick={() => void play(highest)} disabled={highestActive}>
            Play highest learned-ε candidate
          </button>
          {(playback.status === "opening" || playback.status === "playing") && (
            <button type="button" className="rhythm-button rhythm-button--stop" onClick={stop}>Stop playback</button>
          )}
        </div>
        <p className="rhythm-status" role="status" aria-live="polite"><PlaybackNotice playback={playback} /></p>
      </header>

      <aside className="learnable-method-strip" aria-label="Comparison contract">
        <strong>One comparison cohort</strong>
        <span>6 chords</span><span>48 rows</span><span>25 → 62 code</span><span>width 24</span><span>ridge 0.1</span><span>seeds 0–7</span>
      </aside>

      <section className="rhythm-card-grid rhythm-card-grid--midi" aria-label="Learnable modulation search">
        <LearnableSearch corpus={corpus} playback={playback} play={play} stop={stop} />
      </section>

      <footer className="rhythm-method-note">
        <h2>What this score does—and does not—claim</h2>
        <p>
          Mean learned ε is relation- and observer-relative. Seed σ exposes instability. Residual MSE shows information
          the bounded observer did not learn. These values are not numerically comparable with legacy doctrine ε,
          structural ε, realization ε, or a listener rating; the lab keeps those questions separate.
        </p>
      </footer>
    </main>
  );
};

export default LearnableModulationLabApp;
