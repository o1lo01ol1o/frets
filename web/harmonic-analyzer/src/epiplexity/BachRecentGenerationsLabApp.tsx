import { useMemo, useState } from "react";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "../PianoRollView";
import { useMidiRollPlayback, type MidiRollPlaybackState, type MidiRollSequence } from "../useMidiRollPlayback";
import { PlaybackNotice, isActiveSequence, sequenceProgress } from "./PlaybackStatus";
import { SearchResultList } from "./SearchResultList";
import { bachCandidateToMidiRoll } from "./bachDurationWindowCemMidiRoll";
import {
  parsedRecentBachGenerations,
  reportingNondominatedIds,
  type ConditionedCandidate,
  type TriObjectiveCandidate,
} from "./bachRecentGenerationsData";
import "../rhythm-blends.css";
import "./epiplexity-lab.css";
import "./bach-duration-window-cem.css";
import "./bach-recent-generations.css";

const GRID_MODE: PianoRollGridMode = "beat-subdivision";
const NO_TRIM: TrimWindow | null = null;
const ignoreTrimChange = (_next: TrimWindow): void => undefined;
const ignoreAction = (): void => undefined;
const ignoreGridMode = (_mode: PianoRollGridMode): void => undefined;
const ignoreToggle = (_value: boolean): void => undefined;
const TRI_DIRECTIONS = ["generic", "Bach-trained", "transfer", "generic + Bach", "generic + transfer", "Bach + transfer", "balanced"] as const;

type RecentCandidate = ConditionedCandidate | TriObjectiveCandidate;
type GenerationKind = "conditioned" | "tri-objective";

const secondsLabel = (seconds: number): string => {
  const minutes = Math.floor(seconds / 60);
  const remainder = seconds - minutes * 60;
  return minutes > 0 ? `${minutes}m ${remainder.toFixed(1)}s` : `${remainder.toFixed(1)}s`;
};

const isConditioned = (candidate: RecentCandidate): candidate is ConditionedCandidate => "guidance" in candidate;

const CandidateCard = ({
  candidate,
  kind,
  displayIndex,
  concealed,
  reportingNondominated,
  bpm,
  playback,
  play,
  stop,
}: {
  candidate: RecentCandidate;
  kind: GenerationKind;
  displayIndex: number;
  concealed: boolean;
  reportingNondominated: boolean;
  bpm: number;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const window = useMemo(() => ({ percent: 50 }), []);
  const roll = useMemo(() => bachCandidateToMidiRoll(window, candidate, bpm), [bpm, candidate, window]);
  const active = isActiveSequence(playback, candidate.candidateId);
  const sequence = concealed
    ? { ...roll.sequence, label: `Blind recent Bach continuation ${displayIndex + 1}` }
    : roll.sequence;
  const direction = TRI_DIRECTIONS[candidate.island] ?? "unknown";
  const titleId = `${candidate.candidateId}-recent-title`;

  return (
    <article className="rhythm-result bach-cem-result bach-recent-result" aria-labelledby={titleId}>
      <header className="rhythm-result__header">
        <div>
          <p className="rhythm-result__position">
            {concealed ? `Blind candidate ${displayIndex + 1}` : kind === "conditioned" ? "Conditioned scalar pilot" : "Validation Pareto frontier"}
          </p>
          <h3 id={titleId}>
            {concealed
              ? "Listen before revealing"
              : kind === "conditioned"
                ? `Island ${candidate.island + 1} · iteration ${candidate.iteration}`
                : `${direction} island · iteration ${candidate.iteration}`}
          </h3>
        </div>
        {!concealed && (
          <div className="rhythm-result__scores learnable-score-grid bach-recent-score-grid" aria-label="Observer diagnostics">
            {isConditioned(candidate) ? (
              <>
                <span title="Validation full-score epiplexity">validation bits {candidate.validation.fullScore.meanLearnableBits.toFixed(3)}</span>
                <span title="Validation zero-shot prefix-transfer residual; lower is better">validation transfer {candidate.validation.prefixTransfer.meanHeldOutResidualSquare.toFixed(4)}</span>
                <span title="Reporting-only full-score epiplexity">reporting bits {candidate.reporting.fullScore.meanLearnableBits.toFixed(3)}</span>
                <span title="Reporting-only zero-shot prefix-transfer residual; lower is better">reporting transfer {candidate.reporting.prefixTransfer.meanHeldOutResidualSquare.toFixed(4)}</span>
              </>
            ) : (
              <>
                <span title="Reporting-only generic full-score epiplexity; higher is better">generic {candidate.reporting.paretoAxes.genericFullScoreEpiplexityBits.toFixed(3)}</span>
                <span title="Reporting-only Music21-Bach-trained full-score epiplexity; higher is better">Bach-trained {candidate.reporting.paretoAxes.bachTrainedFullScoreEpiplexityBits.toFixed(3)}</span>
                <span title="Reporting-only zero-shot prefix-transfer residual; lower is better">transfer {candidate.reporting.paretoAxes.bachPrefixTransferResidual.toFixed(4)}</span>
                <span className={reportingNondominated ? "bach-recent-status bach-recent-status--robust" : "bach-recent-status"}>
                  {reportingNondominated ? "reporting-nondominated" : "reporting-dominated"}
                </span>
              </>
            )}
          </div>
        )}
      </header>

      <p className="rhythm-result__rank">
        {concealed
          ? "The same two-measure BWV 772 prefix is followed by a concealed one-whole-note continuation. Numerical axes and frontier status remain hidden."
          : `Blue is the exact two-whole-note source prefix. Amber is the generated 50% continuation with ${candidate.generatedOnsetEvents} union-onset events.`}
      </p>

      {concealed ? (
        <section className="bach-cem-blind-player" aria-label={`Blind recent Bach candidate ${displayIndex + 1} audio`}>
          <p>2 whole-note source prefix · 1 whole-note continuation · notation hidden</p>
          <button type="button" onClick={() => void play(sequence)} disabled={active}>
            Play blind candidate {displayIndex + 1}
          </button>
          {active && <button type="button" className="rhythm-button rhythm-button--stop" onClick={stop}>Stop</button>}
        </section>
      ) : (
        <section className="rhythm-card__piano-roll bach-cem-piano-roll" aria-label={`${kind} candidate piano roll`}>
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
            playLabel="Play complete source and continuation"
            stopLabel="Stop"
            durationLabel="3 whole notes total"
            sourceDurationLabel="2 whole-note source prefix"
            minPitchRows={28}
          />
        </section>
      )}

      {!concealed && (
        <details className="rhythm-card__details">
          <summary>Selection and observer details</summary>
          {isConditioned(candidate) ? (
            <dl>
              <div><dt>Candidate</dt><dd>{candidate.candidateId}</dd></div>
              <div><dt>Guidance utility</dt><dd>{candidate.guidance.utility.toFixed(4)}</dd></div>
              <div><dt>Validation utility</dt><dd>{candidate.validation.utility.toFixed(4)}</dd></div>
              <div><dt>Reporting utility</dt><dd>{candidate.reporting.utility.toFixed(4)}</dd></div>
              <div><dt>Reporting adapted residual</dt><dd>{candidate.reporting.prefixTransfer.meanAdaptedResidualSquare.toFixed(4)}</dd></div>
            </dl>
          ) : (
            <dl>
              <div><dt>Candidate</dt><dd>{candidate.candidateId}</dd></div>
              <div><dt>Island update direction</dt><dd>{direction}</dd></div>
              <div><dt>Validation generic bits</dt><dd>{candidate.validation.paretoAxes.genericFullScoreEpiplexityBits.toFixed(4)}</dd></div>
              <div><dt>Validation Bach-trained bits</dt><dd>{candidate.validation.paretoAxes.bachTrainedFullScoreEpiplexityBits.toFixed(4)}</dd></div>
              <div><dt>Validation transfer residual</dt><dd>{candidate.validation.paretoAxes.bachPrefixTransferResidual.toFixed(5)}</dd></div>
              <div><dt>Reporting frontier status</dt><dd>{reportingNondominated ? "nondominated among the 12 published candidates" : "dominated within the 12 published candidates"}</dd></div>
            </dl>
          )}
        </details>
      )}
    </article>
  );
};

const GenerationSection = ({
  kind,
  title,
  eyebrow,
  summary,
  facts,
  candidates,
  robustIds,
  bpm,
  playback,
  play,
  stop,
}: {
  kind: GenerationKind;
  title: string;
  eyebrow: string;
  summary: string;
  facts: readonly string[];
  candidates: readonly RecentCandidate[];
  robustIds: ReadonlySet<string>;
  bpm: number;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const headingId = `${kind}-generation-title`;
  return (
    <section className="rhythm-card rhythm-search bach-cem-search bach-recent-search" aria-labelledby={headingId}>
      <div className="rhythm-search__header bach-recent-search__header">
        <div>
          <p className="rhythm-search__eyebrow">{eyebrow}</p>
          <h2 id={headingId}>{title}</h2>
          <p>{summary}</p>
        </div>
        <ul className="bach-recent-facts" aria-label={`${title} fixed facts`}>
          {facts.map((fact) => <li key={fact}>{fact}</li>)}
        </ul>
      </div>
      <SearchResultList
        searchId={`recent-bach-${kind}`}
        searchTitle={title}
        results={candidates}
        resultId={(candidate) => candidate.candidateId}
        onCollapse={stop}
        initiallyBlind
        renderResult={(candidate, context) => (
          <CandidateCard
            candidate={candidate}
            kind={kind}
            displayIndex={context.displayIndex}
            concealed={context.concealed}
            reportingNondominated={robustIds.has(candidate.candidateId)}
            bpm={bpm}
            playback={playback}
            play={play}
            stop={stop}
          />
        )}
      />
    </section>
  );
};

const BachRecentGenerationsLabApp = () => {
  const parsed = useMemo(() => parsedRecentBachGenerations, []);
  const [bpm, setBpm] = useState(96);
  const { playback, play, stop } = useMidiRollPlayback();

  if (!parsed.ok) {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Recent Bach generations could not be loaded</h1>
        <p>One or more generated artifacts failed the checked browser boundary:</p>
        <ul>{parsed.errors.map((error) => <li key={error}>{error}</li>)}</ul>
        <a href="/">Return to the harmonic analyzer</a>
      </main>
    );
  }

  const robustIds = reportingNondominatedIds(parsed.triObjective.candidates);

  return (
    <main className="rhythm-blend-page epiplexity-lab bach-cem-lab bach-recent-lab">
      <header className="rhythm-hero epiplexity-hero bach-cem-hero bach-recent-hero">
        <nav aria-label="Breadcrumb">
          <a href="/">Harmonic analyzer</a>
          <span aria-hidden="true">/</span>
          <span>Recent Bach generations</span>
        </nav>
        <nav className="lab-domain-nav" aria-label="Bach listening labs">
          <a href="/epiplexity">Harmony</a>
          <a href="/epiplexity/bach-cem">Duration-window CEM</a>
          <a href="/epiplexity/bach-generations" aria-current="page">Recent Bach generations</a>
          <a href="/epiplexity/bach-direct-generations">Direct-CNN frontier</a>
          <a href="/epiplexity/bach-v8-zero-rest">Zero-rest cohort</a>
        </nav>
        <div className="rhythm-hero__content">
          <p className="rhythm-hero__eyebrow">28 published scores · exact rhythm · blind-first</p>
          <h1>Listen across every published Bach continuation search</h1>
          <p>
            The original 12 duration-window scores remain in their dedicated lab. This page adds all four prefix-conditioned candidates and all twelve Music21 three-axis Pareto candidates without hiding failed or reporting-dominated outcomes.
          </p>
          <a className="bach-recent-hero__link" href="/epiplexity/bach-direct-generations">Open the 23 new direct-CNN Pareto generations</a>
          <a className="bach-recent-hero__link" href="/epiplexity/bach-cem">Open the 12 original 50%, 100%, and 150% generations</a>
        </div>
      </header>

      <aside className="learnable-method-strip bach-cem-contract bach-recent-contract" aria-label="Listening and publication contract">
        <strong>Listen before unblinding</strong>
        <span>4 conditioned</span><span>12 three-axis</span><span>12 original</span><span>exact 1/16 grid</span><span>reporting never selects</span>
      </aside>

      <section className="rhythm-card bach-cem-controls bach-recent-controls" aria-labelledby="bach-recent-controls-heading">
        <div>
          <p className="rhythm-search__eyebrow">Shared playback</p>
          <h2 id="bach-recent-controls-heading">One tempo, concealed identities</h2>
          <p>Expand either publication set. Blind order, axes, candidate IDs, and reporting frontier status stay hidden until you choose “Reveal scores.”</p>
        </div>
        <label className="rhythm-tempo-control">
          Playback tempo
          <input type="range" min="48" max="160" value={bpm} onChange={(event) => setBpm(Number(event.currentTarget.value))} />
          <span>{bpm} BPM</span>
        </label>
        <p className="rhythm-status" role="status" aria-live="polite"><PlaybackNotice playback={playback} /></p>
      </section>

      <section className="bach-recent-publication-note" aria-labelledby="publication-note-title">
        <div>
          <p className="rhythm-search__eyebrow">Publication, not retrospective selection</p>
          <h2 id="publication-note-title">All candidates remain audible</h2>
        </div>
        <p>The failed conditioned scalar is retained as evidence of objective mismatch. The three-axis set is the complete validation-selected raw frontier; its seven reporting-nondominated members are labeled only after unblinding.</p>
      </section>

      <div className="bach-recent-sections">
        <GenerationSection
          kind="conditioned"
          eyebrow="Repository-specified 50% pilot · scalar objective"
          title="Prefix-conditioned scalar pilot"
          summary="Four island checkpoints selected by validation utility. All four improved the scalar while worsening zero-shot transfer against actual Bach, so these are diagnostic generations—not claimed Bach-like successes."
          facts={["4 islands", "12 rounds", "128 candidates/island", secondsLabel(parsed.conditioned.wallClockSeconds)]}
          candidates={parsed.conditioned.candidates}
          robustIds={new Set()}
          bpm={bpm}
          playback={playback}
          play={play}
          stop={stop}
        />
        <GenerationSection
          kind="tri-objective"
          eyebrow="50% pilot · raw higher / higher / lower frontier"
          title="Music21-Bach three-axis frontier"
          summary="Twelve candidates selected only by validation Pareto dominance across generic full-score epiplexity, Bach-trained full-score epiplexity, and zero-shot prefix-transfer residual. Reporting observations are shown afterward."
          facts={["7 typed islands", "8 fixed rounds", `${parsed.triObjective.guidanceFrontierSize} guidance-frontier scores`, `${robustIds.size} reporting-nondominated`]}
          candidates={parsed.triObjective.candidates}
          robustIds={robustIds}
          bpm={bpm}
          playback={playback}
          play={play}
          stop={stop}
        />
      </div>

      <footer className="rhythm-method-note bach-recent-method-note">
        <h2>How to read the axes</h2>
        <p>Generic and Bach-trained full-score epiplexity are maximized; zero-shot prefix-transfer residual is minimized. Full-score epiplexity is not a Bach-likeness likelihood, and reporting-only observations do not retroactively select candidates. Compare raw values only within the matched 50% relation.</p>
      </footer>
    </main>
  );
};

export default BachRecentGenerationsLabApp;
