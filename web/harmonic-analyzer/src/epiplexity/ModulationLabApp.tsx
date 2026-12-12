import { useMemo } from "react";
import rawModulationBlends from "../generated/modulationBlends.json";
import { parseModulationCorpus } from "./modulationData";
import { modulationResultToMidiRoll } from "./modulationMidiRoll";
import { ModulationSearchView } from "./ModulationSearchView";
import { PlaybackNotice, isActiveSequence } from "./PlaybackStatus";
import { useMidiRollPlayback } from "../useMidiRollPlayback";
import "../rhythm-blends.css";
import "./epiplexity-lab.css";

const parsedCorpus = parseModulationCorpus(rawModulationBlends as unknown);

const ModulationLabApp = () => {
  const parsed = useMemo(() => parsedCorpus, []);
  const { playback, play, stop } = useMidiRollPlayback();

  if (parsed.status === "error") {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Modulation listening data could not be loaded</h1>
        <p>The versioned Haskell corpus failed its checked browser boundary:</p>
        <ul>{parsed.errors.map((error) => <li key={error}>{error}</li>)}</ul>
        <a href="/epiplexity">Return to harmony experiments</a>
      </main>
    );
  }

  const search = parsed.corpus.searches[0];
  const lowest = modulationResultToMidiRoll(search, search.results[0], search.bpm).sequence;
  const lowestActive = isActiveSequence(playback, lowest.id);

  return (
    <main className="rhythm-blend-page epiplexity-lab">
      <header className="rhythm-hero epiplexity-hero modulation-hero">
        <nav aria-label="Breadcrumb">
          <a href="/">Harmonic analyzer</a>
          <span aria-hidden="true">/</span>
          <span>Epiplexity listening lab</span>
        </nav>
        <nav className="lab-domain-nav" aria-label="Listening domains">
          <a href="/epiplexity/rhythm">Rhythm</a>
          <a href="/epiplexity">Harmony</a>
          <a href="/epiplexity/modulation" aria-current="page">Geometric modulation</a>
          <a href="/epiplexity/structural">Structural modulation</a>
          <a href="/epiplexity/learnable-modulation">Learnable novelty</a>
          <a href="/epiplexity/ten-chord-bo">Ten-chord BO</a>
          <a href="/epiplexity/fixed-cardinality-random">Cardinality random</a>
          <a href="/epiplexity/factorial">Pitch × rhythm</a>
        </nav>
        <p className="rhythm-hero__kicker">Checked pivot modulation · two tonal readings per pivot</p>
        <h1>Hear a key change through proven common-chord pivots</h1>
        <p className="rhythm-hero__lede">
          The first study moves from C major to G major. Each interior chord carries one exact
          registered voicing and two checked functional readings—one in each key—before its
          voice-leading fit and reservoir epiplexity are scored.
        </p>
        <div className="rhythm-hero__actions">
          <button type="button" onClick={() => void play(lowest)} disabled={lowestActive}>
            Play lowest-epiplexity modulation
          </button>
          {(playback.status === "opening" || playback.status === "playing") && (
            <button type="button" className="rhythm-button rhythm-button--stop" onClick={stop}>
              Stop playback
            </button>
          )}
        </div>
        <p className="rhythm-status" role="status" aria-live="polite">
          <PlaybackNotice playback={playback} />
        </p>
      </header>

      <section className="rhythm-card-grid rhythm-card-grid--midi" aria-label="Modulation searches">
        <ModulationSearchView search={search} playback={playback} play={play} stop={stop} />
      </section>

      <footer className="rhythm-method-note">
        <h2>What is held constant</h2>
        <p>
          Every candidate uses the same C-major tonic, G-major tonic, sustained drawbar-organ
          timbre, tempo, six-bar grammar, and bounded exact arrow search. Only the ordered pair of
          checked pivots and its resulting voice-leading evidence changes.
        </p>
      </footer>
    </main>
  );
};

export default ModulationLabApp;
