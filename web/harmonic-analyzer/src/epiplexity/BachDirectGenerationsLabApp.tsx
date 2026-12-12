import { useMemo, useState } from "react";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "../PianoRollView";
import { useMidiRollPlayback, type MidiRollPlaybackState, type MidiRollSequence } from "../useMidiRollPlayback";
import { bachCandidateToMidiRoll } from "./bachDurationWindowCemMidiRoll";
import { PlaybackNotice, isActiveSequence, sequenceProgress } from "./PlaybackStatus";
import {
  directReportingNondominatedIds,
  parsedDirectGenerations,
  type DirectGenerationCandidate,
} from "./bachDirectGenerationsData";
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
const DIRECTIONS = ["generic", "direct CNN", "transfer", "generic + direct", "generic + transfer", "direct + transfer", "balanced"] as const;

const hoursLabel = (seconds: number): string => `${(seconds / 3600).toFixed(2)} hours`;

const DirectCandidateCard = ({
  candidate,
  index,
  reportingNondominated,
  bpm,
  playback,
  play,
  stop,
}: {
  candidate: DirectGenerationCandidate;
  index: number;
  reportingNondominated: boolean;
  bpm: number;
  playback: MidiRollPlaybackState;
  play: (sequence: MidiRollSequence) => Promise<void>;
  stop: () => void;
}) => {
  const roll = useMemo(() => bachCandidateToMidiRoll({ percent: 50 }, candidate, bpm), [bpm, candidate]);
  const active = isActiveSequence(playback, candidate.candidateId);
  const axes = candidate.reporting.paretoAxes;
  const validation = candidate.validation.paretoAxes;
  const direction = DIRECTIONS[candidate.island] ?? "unknown";
  const titleId = `${candidate.candidateId}-direct-title`;

  return (
    <article className="rhythm-result bach-cem-result bach-recent-result" aria-labelledby={titleId}>
      <header className="rhythm-result__header">
        <div>
          <p className="rhythm-result__position">Published frontier candidate {index + 1}</p>
          <h2 id={titleId}>{direction} island · iteration {candidate.iteration}</h2>
        </div>
        <div className="rhythm-result__scores learnable-score-grid bach-recent-score-grid" aria-label="Reporting-only observer diagnostics">
          <span title="Reporting-only generic full-score epiplexity; higher is better">generic {axes.genericFullScoreEpiplexityBits.toFixed(3)}</span>
          <span title="Reporting-only direct-CNN full-score epiplexity; higher is better">direct CNN {axes.directCnnFullScoreEpiplexityBits.toFixed(3)}</span>
          <span title="Reporting-only predictive-observer prefix-transfer residual; lower is better">transfer {axes.predictiveObserverPrefixTransferResidual.toFixed(4)}</span>
          <span className={reportingNondominated ? "bach-recent-status bach-recent-status--robust" : "bach-recent-status"}>
            {reportingNondominated ? "reporting-nondominated" : "reporting-dominated"}
          </span>
        </div>
      </header>

      <p className="rhythm-result__rank">
        Blue is the exact two-whole-note BWV 772 source prefix. Amber is the generated one-whole-note continuation with {candidate.generatedOnsetEvents} union-onset events. Scores are shown directly; nothing is concealed.
      </p>

      <section className="rhythm-card__piano-roll bach-cem-piano-roll" aria-label={`Direct-CNN candidate ${index + 1} piano roll`}>
        <PianoRollView
          events={roll.sequence.events}
          totalSeconds={roll.sequence.totalSeconds}
          sourceTotalSeconds={roll.sourceTotalSeconds}
          progress={sequenceProgress(playback, candidate.candidateId)}
          isPlaying={active}
          onPlay={() => void play(roll.sequence)}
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
          playLabel={`Play candidate ${index + 1}`}
          stopLabel="Stop"
          durationLabel="3 whole notes total"
          sourceDurationLabel="2 whole-note source prefix"
          minPitchRows={28}
        />
      </section>

      <details className="rhythm-card__details">
        <summary>Selection, validation, and provenance details</summary>
        <dl>
          <div><dt>Candidate</dt><dd>{candidate.candidateId}</dd></div>
          <div><dt>Island update direction</dt><dd>{direction}</dd></div>
          <div><dt>Validation generic bits</dt><dd>{validation.genericFullScoreEpiplexityBits.toFixed(4)}</dd></div>
          <div><dt>Validation direct-CNN bits</dt><dd>{validation.directCnnFullScoreEpiplexityBits.toFixed(4)}</dd></div>
          <div><dt>Validation transfer residual</dt><dd>{validation.predictiveObserverPrefixTransferResidual.toFixed(5)}</dd></div>
          <div><dt>Temporal relation</dt><dd>46 fixed grid positions</dd></div>
          <div><dt>Relation SHA-256</dt><dd><code>{candidate.temporalRelationSha256}</code></dd></div>
          <div><dt>Reporting frontier status</dt><dd>{reportingNondominated ? "nondominated among the 23 published candidates" : "dominated within the 23 published candidates"}</dd></div>
        </dl>
      </details>
    </article>
  );
};

const BachDirectGenerationsLabApp = () => {
  const parsed = useMemo(() => parsedDirectGenerations, []);
  const [bpm, setBpm] = useState(96);
  const { playback, play, stop } = useMidiRollPlayback();

  if (!parsed.ok) {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Direct-CNN Bach generations could not be loaded</h1>
        <p>The generated artifact failed the checked browser boundary:</p>
        <ul>{parsed.errors.map((error) => <li key={error}>{error}</li>)}</ul>
        <a href="/epiplexity/bach-generations">Return to Bach generations</a>
      </main>
    );
  }

  const pilot = parsed.value;
  const robustIds = directReportingNondominatedIds(pilot.candidates);

  return (
    <main className="rhythm-blend-page epiplexity-lab bach-cem-lab bach-recent-lab">
      <header className="rhythm-hero epiplexity-hero bach-cem-hero bach-recent-hero">
        <nav aria-label="Breadcrumb">
          <a href="/">Harmonic analyzer</a><span aria-hidden="true">/</span><a href="/epiplexity/bach-generations">Bach generations</a><span aria-hidden="true">/</span><span>Direct CNN</span>
        </nav>
        <nav className="lab-domain-nav" aria-label="Bach listening labs">
          <a href="/epiplexity/bach-cem">Duration-window CEM</a>
          <a href="/epiplexity/bach-generations">Earlier generations</a>
          <a href="/epiplexity/bach-direct-generations" aria-current="page">Direct-CNN frontier</a>
          <a href="/epiplexity/bach-v8-zero-rest">Zero-rest cohort</a>
        </nav>
        <div className="rhythm-hero__content">
          <p className="rhythm-hero__eyebrow">23 published scores · direct-CNN Pareto frontier · immediately playable</p>
          <h1>BWV 772 direct-epiplexity continuations</h1>
          <p>Every validation-selected 50% continuation is shown below with its complete score and reporting-only diagnostics. Direct-CNN epiplexity is a distinct raw axis; it does not replace the generic or predictive-transfer observations.</p>
        </div>
      </header>

      <aside className="learnable-method-strip bach-cem-contract bach-recent-contract" aria-label="Publication contract">
        <strong>Complete raw frontier</strong><span>23 playable scores</span><span>46 temporal positions</span><span>8 fixed rounds</span><span>reporting never selects</span>
      </aside>

      <section className="rhythm-card bach-cem-controls bach-recent-controls" aria-labelledby="direct-controls-heading">
        <div>
          <p className="rhythm-search__eyebrow">Shared playback</p>
          <h2 id="direct-controls-heading">All scores visible</h2>
          <p>No blind or reveal step. Use any play button to hear the two-measure source followed by its generated 50% continuation.</p>
        </div>
        <label className="rhythm-tempo-control">Playback tempo
          <input type="range" min="48" max="160" value={bpm} onChange={(event) => setBpm(Number(event.currentTarget.value))} />
          <span>{bpm} BPM</span>
        </label>
        <p className="rhythm-status" role="status" aria-live="polite"><PlaybackNotice playback={playback} /></p>
      </section>

      <section className="bach-recent-publication-note" aria-labelledby="direct-publication-title">
        <div><p className="rhythm-search__eyebrow">Fixed production run</p><h2 id="direct-publication-title">{pilot.validationFrontierSize} validation-frontier candidates</h2></div>
        <p>{pilot.guidanceFrontierSize} guidance-frontier scores entered validation after seven typed islands and eight rounds. The run took {hoursLabel(pilot.wallClockSeconds)}; {robustIds.size} candidates remain nondominated under reporting-only seeds.</p>
      </section>

      <ol className="rhythm-result-list" aria-label="Direct-CNN BWV 772 generation results">
        {pilot.candidates.map((candidate, index) => (
          <li key={candidate.candidateId}>
            <DirectCandidateCard candidate={candidate} index={index} reportingNondominated={robustIds.has(candidate.candidateId)} bpm={bpm} playback={playback} play={play} stop={stop} />
          </li>
        ))}
      </ol>

      <footer className="rhythm-method-note bach-recent-method-note">
        <h2>How to read the axes</h2>
        <p>Generic and direct-CNN full-score epiplexity are maximized; predictive-observer prefix-transfer residual is minimized. Raw values are comparable here because every candidate uses the same 46-position fixed-grid temporal relation. Reporting-only labels are observations after validation selection.</p>
      </footer>
    </main>
  );
};

export default BachDirectGenerationsLabApp;
