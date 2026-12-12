import { useEffect, useMemo, useState } from "react";
import PianoRollView, { type PianoRollGridMode, type TrimWindow } from "../PianoRollView";
import { useMidiRollPlayback, type MidiRollPlaybackState } from "../useMidiRollPlayback";
import {
  parsedBachV8ZeroRestCorpus,
  type BachV8ZeroRestCandidate,
  type BachV8ZeroRestParseResult,
} from "./bachV8ZeroRestData";
import { bachV8ZeroRestCandidateToMidiRoll } from "./bachV8ZeroRestMidiRoll";
import { isActiveSequence, sequenceProgress } from "./PlaybackStatus";
import "../rhythm-blends.css";
import "./epiplexity-lab.css";
import "./bach-duration-window-cem.css";
import "./bach-recent-generations.css";
import "./bach-v8-zero-rest.css";

const GRID_MODE: PianoRollGridMode = "beat-subdivision";
const NO_TRIM: TrimWindow | null = null;
const ignoreTrimChange = (_next: TrimWindow): void => undefined;
const ignoreAction = (): void => undefined;
const ignoreGridMode = (_mode: PianoRollGridMode): void => undefined;
const ignoreToggle = (_value: boolean): void => undefined;

type SortMode = "retained" | "validation" | "guidance" | "sample";

const candidateName = (candidate: BachV8ZeroRestCandidate): string =>
  candidate.kind === "actual"
    ? "Actual Bach reference"
    : `Matched control ${String((candidate.controlIndex ?? 0) + 1).padStart(2, "0")}`;

const playbackNotice = (playback: MidiRollPlaybackState): string => {
  switch (playback.status) {
    case "idle":
      return "Ready. Choose a continuation, then play the complete excerpt.";
    case "opening":
      return `Opening the Web Audio piano for ${playback.label}…`;
    case "playing":
      return `Playing ${playback.label}…`;
    case "error":
      return `MIDI error: ${playback.message}`;
  }
};

const orderCandidates = (
  candidates: readonly BachV8ZeroRestCandidate[],
  sortMode: SortMode,
): readonly BachV8ZeroRestCandidate[] => {
  const actual = candidates.find((candidate) => candidate.kind === "actual");
  const controls = candidates.filter((candidate) => candidate.kind === "control");
  controls.sort((left, right) => {
    switch (sortMode) {
      case "validation":
        return left.observers.validation.trainedRank - right.observers.validation.trainedRank;
      case "guidance":
        return left.observers.guidance.trainedRank - right.observers.guidance.trainedRank;
      case "sample":
        return (left.globalSample ?? 0) - (right.globalSample ?? 0);
      case "retained":
        return (left.controlIndex ?? 0) - (right.controlIndex ?? 0);
    }
  });
  return actual ? [actual, ...controls] : controls;
};

const candidateOrderDetail = (
  candidate: BachV8ZeroRestCandidate,
  sortMode: SortMode,
): string => {
  switch (sortMode) {
    case "validation":
      return `validation rank ${candidate.observers.validation.trainedRank} · ${candidate.observers.validation.trainedBits.toFixed(4)} bits`;
    case "guidance":
      return `guidance rank ${candidate.observers.guidance.trainedRank} · ${candidate.observers.guidance.trainedBits.toFixed(4)} bits`;
    case "retained":
      return `retained position ${(candidate.controlIndex ?? 0) + 1}`;
    case "sample":
      return `global trace ${candidate.globalSample ?? 0}`;
  }
};

const ScoreTile = ({
  label,
  value,
  rank,
}: {
  label: string;
  value: number;
  rank: number;
}) => (
  <div className="zero-rest-score-tile">
    <dt>{label}</dt>
    <dd>
      {value.toFixed(4)} <span>bits</span>
      <small>rank {rank} / 49</small>
    </dd>
  </div>
);

const CandidateDetail = ({
  candidate,
  actual,
  bpm,
  playback,
  play,
  stop,
}: {
  candidate: BachV8ZeroRestCandidate;
  actual: BachV8ZeroRestCandidate;
  bpm: number;
  playback: MidiRollPlaybackState;
  play: ReturnType<typeof useMidiRollPlayback>["play"];
  stop: ReturnType<typeof useMidiRollPlayback>["stop"];
}) => {
  const roll = useMemo(() => bachV8ZeroRestCandidateToMidiRoll(candidate, bpm), [bpm, candidate]);
  const active = isActiveSequence(playback, candidate.candidateId);
  const validationDelta = candidate.observers.validation.trainedBits - actual.observers.validation.trainedBits;
  const titleId = `${candidate.candidateId}-zero-rest-title`;

  return (
    <article className="rhythm-card zero-rest-detail" aria-labelledby={titleId}>
      <header className="zero-rest-detail__header">
        <div>
          <p className="rhythm-result__position">
            {candidate.kind === "actual" ? "Reference continuation" : `Retained trace ${candidate.globalSample}`}
          </p>
          <h2 id={titleId}>{candidateName(candidate)}</h2>
          <p className="zero-rest-candidate-id"><code>{candidate.candidateId}</code></p>
        </div>
        <span className={candidate.kind === "actual" ? "zero-rest-kind zero-rest-kind--actual" : "zero-rest-kind"}>
          {candidate.kind === "actual" ? "Bach" : "zero-rest control"}
        </span>
      </header>

      <p className="zero-rest-listening-key">
        <span className="zero-rest-swatch zero-rest-swatch--source" aria-hidden="true" />
        Blue is the shared two-whole-note source prefix.
        <span className="zero-rest-swatch zero-rest-swatch--continuation" aria-hidden="true" />
        Amber is the one-whole-note {candidate.kind === "actual" ? "actual" : "generated"} continuation.
      </p>

      <dl className="zero-rest-score-grid" aria-label="Opened-observer descriptive scores">
        <ScoreTile label="Guidance trained" value={candidate.observers.guidance.trainedBits} rank={candidate.observers.guidance.trainedRank} />
        <ScoreTile label="Validation trained" value={candidate.observers.validation.trainedBits} rank={candidate.observers.validation.trainedRank} />
        <ScoreTile label="Guidance learned gain" value={candidate.observers.guidance.learnedGainBits} rank={candidate.observers.guidance.learnedGainRank} />
        <ScoreTile label="Validation learned gain" value={candidate.observers.validation.learnedGainBits} rank={candidate.observers.validation.learnedGainRank} />
      </dl>

      <section className="rhythm-card__piano-roll bach-cem-piano-roll zero-rest-piano-roll" aria-label={`${candidateName(candidate)} piano roll`}>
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
          playLabel={`Play ${candidateName(candidate)}`}
          stopLabel="Stop"
          durationLabel="3 whole notes · 12 quarter-note beats"
          sourceDurationLabel="2 whole-note shared source prefix"
          minPitchRows={28}
        />
      </section>

      <p className="zero-rest-rank-note">
        {candidate.kind === "actual"
          ? "Actual Bach ranks first after training under both already-opened observer roles; its initialized rank was 12 of 49."
          : `Validation-trained difference from actual Bach: ${validationDelta >= 0 ? "+" : ""}${validationDelta.toFixed(4)} bits. Higher-is-better ranks are descriptive within this matched cohort only.`}
      </p>

      <details className="rhythm-card__details zero-rest-details">
        <summary>Structure, scoring, and evidence</summary>
        <dl>
          <div><dt>Generated rows</dt><dd>{candidate.generatedRowCount}</dd></div>
          <div><dt>Generated rest rows</dt><dd>{candidate.generatedRestRows}</dd></div>
          <div><dt>Union-onset events</dt><dd>{candidate.generatedOnsetEvents}</dd></div>
          <div><dt>Pitch range</dt><dd>{candidate.diagnostics.pitchRange} semitones</dd></div>
          <div><dt>Mean melodic interval</dt><dd>{candidate.diagnostics.meanAbsoluteMelodicInterval.toFixed(3)} semitones</dd></div>
          <div><dt>Initialized guidance rank</dt><dd>{candidate.observers.guidance.initializedRank} / 49</dd></div>
          <div><dt>Initialized validation rank</dt><dd>{candidate.observers.validation.initializedRank} / 49</dd></div>
          {candidate.globalSample !== null && <div><dt>Global trace</dt><dd>{candidate.globalSample}</dd></div>}
          <div><dt>Score wire SHA-256</dt><dd><code>{candidate.wireSha256}</code></dd></div>
          <div><dt>Structural SHA-256</dt><dd><code>{candidate.structuralSha256}</code></dd></div>
        </dl>
      </details>
    </article>
  );
};

const BachV8ZeroRestLabApp = () => {
  const [parsed, setParsed] = useState<BachV8ZeroRestParseResult | null>(null);
  const [bpm, setBpm] = useState(96);
  const [sortMode, setSortMode] = useState<SortMode>("validation");
  const [selectedId, setSelectedId] = useState("bach-v8-zero-rest-actual-bach");
  const { playback, play, stop } = useMidiRollPlayback();

  useEffect(() => {
    let active = true;
    void parsedBachV8ZeroRestCorpus.then((result) => {
      if (active) setParsed(result);
    });
    return () => {
      active = false;
    };
  }, []);

  if (parsed === null) {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Checking the zero-rest matched cohort</h1>
        <p role="status">Verifying the canonical browser payload and its SHA-256 evidence binding…</p>
      </main>
    );
  }

  if (!parsed.ok) {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Zero-rest matched generations could not be loaded</h1>
        <p>The hash-bound browser corpus failed its checked boundary:</p>
        <ul>{parsed.errors.map((error) => <li key={error}>{error}</li>)}</ul>
        <a href="/epiplexity/bach-generations">Return to Bach generations</a>
      </main>
    );
  }

  const corpus = parsed.value;
  const ordered = orderCandidates(corpus.candidates, sortMode);
  const selected = corpus.candidates.find((candidate) => candidate.candidateId === selectedId) ?? corpus.candidates[0];
  const actual = corpus.candidates[0];
  const selectedPosition = ordered.findIndex((candidate) => candidate.candidateId === selected.candidateId);
  const actualRoll = bachV8ZeroRestCandidateToMidiRoll(actual, bpm);
  const anyActive = playback.status === "opening" || playback.status === "playing";
  const selectCandidate = (candidateId: string): void => {
    stop();
    setSelectedId(candidateId);
  };
  const changeTempo = (nextBpm: number): void => {
    stop();
    setBpm(nextBpm);
  };

  return (
    <main className="rhythm-blend-page epiplexity-lab bach-cem-lab bach-recent-lab zero-rest-lab">
      <header className="rhythm-hero epiplexity-hero bach-cem-hero bach-recent-hero zero-rest-hero">
        <nav aria-label="Breadcrumb">
          <a href="/">Harmonic analyzer</a><span aria-hidden="true">/</span><a href="/epiplexity/bach-generations">Bach generations</a><span aria-hidden="true">/</span><span>Zero-rest matched cohort</span>
        </nav>
        <nav className="lab-domain-nav" aria-label="Bach listening labs">
          <a href="/epiplexity/bach-cem">Duration-window CEM</a>
          <a href="/epiplexity/bach-generations">Recent generations</a>
          <a href="/epiplexity/bach-direct-generations">Direct-CNN frontier</a>
          <a href="/epiplexity/bach-v8-zero-rest" aria-current="page">Zero-rest cohort</a>
        </nav>
        <div className="rhythm-hero__content">
          <p className="rhythm-hero__eyebrow">BWV 772 · 48 matched controls · browser piano</p>
          <h1>Hear the zero-rest matched cohort</h1>
          <p>
            Every option shares the exact two-whole-note source prefix, then continues for one whole note with exactly 24 sounded rows and no generated rests. Compare all 48 retained controls against the actual Bach continuation on one source-marked MIDI roll.
          </p>
        </div>
      </header>

      <aside className="learnable-method-strip bach-cem-contract bach-recent-contract zero-rest-contract" aria-label="Exploration facts">
        <strong>Hash-bound descriptive exploration</strong>
        <span>16,777,216 traces</span><span>10,337 zero-rest wires</span><span>48 / 48 retained</span><span>0 duplicates</span><span>observer ρ {corpus.trainedSpearmanRandom.toFixed(3)}</span>
      </aside>

      <section className="zero-rest-caveat" aria-labelledby="zero-rest-caveat-title">
        <div>
          <p className="rhythm-search__eyebrow">Interpretation boundary</p>
          <h2 id="zero-rest-caveat-title">Listen descriptively—not as a causal rest test</h2>
        </div>
        <p>The zero-rest condition was chosen after the G0 rest association was observed, and both observer roles were already open. These ranks do not identify a causal rest effect and do not authorize adaptive CEM.</p>
      </section>

      <section className="rhythm-card zero-rest-controls" aria-labelledby="zero-rest-controls-heading">
        <div className="zero-rest-controls__intro">
          <p className="rhythm-search__eyebrow">Shared transport</p>
          <h2 id="zero-rest-controls-heading">Choose one continuation</h2>
          <p>Use the complete-cohort selector or step through its current order. Changing candidate or tempo stops the active excerpt.</p>
        </div>
        <div className="zero-rest-control-grid">
          <div className="zero-rest-control-field">
            <label htmlFor="zero-rest-sort">Candidate order</label>
            <select id="zero-rest-sort" value={sortMode} onChange={(event) => setSortMode(event.currentTarget.value as SortMode)}>
              <option value="validation">Validation trained rank</option>
              <option value="guidance">Guidance trained rank</option>
              <option value="retained">Retained trace order</option>
              <option value="sample">Global trace number</option>
            </select>
          </div>
          <div className="zero-rest-control-field">
            <label htmlFor="zero-rest-candidate">Continuation</label>
            <select id="zero-rest-candidate" value={selected.candidateId} onChange={(event) => selectCandidate(event.currentTarget.value)} aria-describedby="zero-rest-selection-help">
              <optgroup label="Reference">
                <option value={actual.candidateId}>Actual Bach reference · rank 1 / 49</option>
              </optgroup>
              <optgroup label="Matched zero-rest controls">
                {ordered.filter((candidate) => candidate.kind === "control").map((candidate) => (
                  <option key={candidate.candidateId} value={candidate.candidateId}>
                    {candidateName(candidate)} · {candidateOrderDetail(candidate, sortMode)}
                  </option>
                ))}
              </optgroup>
            </select>
            <small id="zero-rest-selection-help">49 complete excerpts; the actual reference remains pinned first.</small>
          </div>
          <div className="rhythm-tempo-control zero-rest-tempo zero-rest-control-field">
            <label htmlFor="zero-rest-tempo">Playback tempo</label>
            <input id="zero-rest-tempo" type="range" min="48" max="160" value={bpm} onChange={(event) => changeTempo(Number(event.currentTarget.value))} />
            <span>{bpm} BPM</span>
          </div>
        </div>
        <div className="zero-rest-transport" aria-label="Candidate navigation and reference playback">
          <button type="button" className="lab-button--quiet" disabled={selectedPosition <= 0} onClick={() => selectCandidate(ordered[selectedPosition - 1].candidateId)}>Previous</button>
          <span>{selectedPosition + 1} of {ordered.length}</span>
          <button type="button" className="lab-button--quiet" disabled={selectedPosition >= ordered.length - 1} onClick={() => selectCandidate(ordered[selectedPosition + 1].candidateId)}>Next</button>
          {selected.kind !== "actual" && (
            <button type="button" className="lab-button--quiet" disabled={isActiveSequence(playback, actual.candidateId)} onClick={() => void play(actualRoll.sequence)}>Play Bach reference</button>
          )}
          {anyActive && <button type="button" className="rhythm-button rhythm-button--stop" onClick={stop}>Stop playback</button>}
        </div>
        <p className={playback.status === "error" ? "rhythm-status rhythm-status__error" : "rhythm-status"} role="status" aria-live="polite">{playbackNotice(playback)}</p>
      </section>

      <section className="zero-rest-workbench" aria-label="Selected continuation listening workbench">
        <aside className="rhythm-card zero-rest-observation" aria-labelledby="zero-rest-observation-title">
          <p className="rhythm-search__eyebrow">Matched observation</p>
          <h2 id="zero-rest-observation-title">What stays fixed</h2>
          <dl>
            <div><dt>Source</dt><dd>2 whole notes</dd></div>
            <div><dt>Continuation</dt><dd>1 whole note</dd></div>
            <div><dt>Serialized rows</dt><dd>24</dd></div>
            <div><dt>Generated rests</dt><dd>0</dd></div>
            <div><dt>Voices</dt><dd>2</dd></div>
            <div><dt>Metric</dt><dd>full-context suffix epiplexity</dd></div>
          </dl>
          <p>Both opened roles use the same candidate set. Scores are shown separately so agreement is visible rather than silently averaged away.</p>
        </aside>
        <CandidateDetail candidate={selected} actual={actual} bpm={bpm} playback={playback} play={play} stop={stop} />
      </section>

      <footer className="rhythm-method-note bach-recent-method-note zero-rest-method-note">
        <h2>Evidence preserved in the listening boundary</h2>
        <p>All 48 retained scores replay semantically equal to their recorded traces; the historical G0 and V8 artifact trees remained unchanged. The browser corpus is derived only after checking the source manifest bindings for cohort, results, analysis, authorization, and semantic replay evidence.</p>
      </footer>
    </main>
  );
};

export default BachV8ZeroRestLabApp;
