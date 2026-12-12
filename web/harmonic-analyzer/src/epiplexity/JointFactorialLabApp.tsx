import { useMemo } from "react";
import rawJointFactorial from "../generated/jointFactorial.json";
import {
  parseJointFactorialCorpus,
  type FactorLevel,
  type JointFactorialCell,
} from "./jointFactorialData";
import { jointFactorialCellToMidiRoll } from "./jointFactorialMidiRoll";
import { PlaybackNotice, isActiveSequence } from "./PlaybackStatus";
import { useMidiRollPlayback } from "../useMidiRollPlayback";
import "../rhythm-blends.css";
import "./epiplexity-lab.css";

const parsedCorpus = parseJointFactorialCorpus(rawJointFactorial as unknown);

const displayLevel = (level: FactorLevel): string =>
  level === "low" ? "Low" : "High";

const Cell = ({
  cell,
  active,
  play,
}: {
  cell: JointFactorialCell;
  active: boolean;
  play: () => void;
}) => (
  <article className="factorial-cell" aria-labelledby={`${cell.id}-title`}>
    <p className="factorial-cell__coordinate">{displayLevel(cell.pitchLevel)} pitch × {displayLevel(cell.rhythmLevel)} rhythm</p>
    <h3 id={`${cell.id}-title`}>{cell.id.split("-").join(" ")}</h3>
    <div className="factorial-cell__scores" aria-label="Separate and joint epiplexity scores">
      <span>Pitch ε <b>{cell.pitchScore.toFixed(3)}</b></span>
      <span>Rhythm ε <b>{cell.rhythmScore.toFixed(3)}</b></span>
      <span>Joint ε <b>{cell.jointScore.toFixed(3)}</b></span>
    </div>
    <div className="factorial-rhythm-strip" aria-label="Exact four-beat rhythm profile">
      {cell.rhythmSpans.map((span, index) => (
        <span
          key={`${span.onset.label}-${index}`}
          style={{ flexGrow: span.duration.value }}
          data-accent={span.accent}
          title={`${span.onset.label} + ${span.duration.label} beats, ${span.accent}`}
        >
          {span.duration.label}
        </span>
      ))}
    </div>
    <p className="factorial-cell__motion">
      Six bars: source ×2 · frames 4 and 7 · target ×2. The exact four-span rhythm
      repeats inside every bar.
    </p>
    <button type="button" onClick={play} disabled={active} aria-pressed={active}>
      {active ? "Playing this cell…" : "Play this cell"}
    </button>
  </article>
);

const JointFactorialLabApp = () => {
  const parsed = useMemo(() => parsedCorpus, []);
  const { playback, play, stop } = useMidiRollPlayback();

  if (parsed.status === "error") {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Joint pitch/rhythm data could not be loaded</h1>
        <ul>{parsed.errors.map((error) => <li key={error}>{error}</li>)}</ul>
        <a href="/epiplexity">Return to harmony experiments</a>
      </main>
    );
  }

  const { corpus } = parsed;
  return (
    <main className="rhythm-blend-page epiplexity-lab factorial-lab">
      <header className="rhythm-hero epiplexity-hero">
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
          <a href="/epiplexity/fixed-cardinality-random">Cardinality random</a>
          <a href="/epiplexity/factorial" aria-current="page">Pitch × rhythm</a>
        </nav>
        <p className="rhythm-hero__kicker">Controlled 2×2 factorial · exact rational rhythm</p>
        <h1>{corpus.title}</h1>
        <p className="rhythm-hero__lede">
          This matrix changes pitch-path epiplexity and cadence-rhythm epiplexity independently.
          Compare across a row to hear rhythm alone, down a column to hear pitch alone, and along
          the diagonal to hear both factors change.
        </p>
        {(playback.status === "opening" || playback.status === "playing") && (
          <div className="rhythm-hero__actions">
            <button type="button" className="rhythm-button rhythm-button--stop" onClick={stop}>Stop playback</button>
          </div>
        )}
        <p className="rhythm-status" role="status" aria-live="polite"><PlaybackNotice playback={playback} /></p>
      </header>

      <section className="factorial-matrix" aria-labelledby="factorial-matrix-title">
        <h2 id="factorial-matrix-title">Four controlled cells</h2>
        <div className="factorial-matrix__axis factorial-matrix__axis--columns" aria-hidden="true">
          <span>Low rhythm</span><span>High rhythm</span>
        </div>
        {["low", "high"].map((pitch) => (
          <section className="factorial-matrix__row" key={pitch} aria-label={`${pitch} pitch complexity row`}>
            <h3>{displayLevel(pitch as FactorLevel)} pitch</h3>
            {(["low", "high"] as const).map((rhythm) => {
              const cell = corpus.cells.find(
                (candidate) =>
                  candidate.pitchLevel === pitch && candidate.rhythmLevel === rhythm,
              );
              if (!cell) return null;
              const roll = jointFactorialCellToMidiRoll(cell, corpus.bpm);
              return (
                <Cell
                  key={cell.id}
                  cell={cell}
                  active={isActiveSequence(playback, cell.id)}
                  play={() => void play(roll.sequence)}
                />
              );
            })}
          </section>
        ))}
      </section>

      <footer className="rhythm-method-note">
        <h2>Interpret the matrix, not a single number</h2>
        <p>
          Pitch ε is identical across each row pair; rhythm ε is identical down each column pair.
          Joint ε comes from the product doctrine, including cross-observations. Tempo, timbre,
          endpoint chords, bar grammar, playback channels, and accent-velocity mapping remain fixed.
        </p>
      </footer>
    </main>
  );
};

export default JointFactorialLabApp;
