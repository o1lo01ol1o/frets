import { useMemo } from "react";
import rawHarmonicBlends from "../generated/harmonicBlends.json";
import { parseHarmonicCorpus } from "./harmonyData";
import {
  harmonyCollectionToMidiRoll,
  harmonyResultToMidiRoll,
} from "./harmonyMidiRoll";
import { HarmonySearchView } from "./HarmonySearchView";
import { PlaybackNotice, isActiveSequence } from "./PlaybackStatus";
import { useMidiRollPlayback } from "../useMidiRollPlayback";
import "../rhythm-blends.css";
import "./epiplexity-lab.css";

const parsedCorpus = parseHarmonicCorpus(rawHarmonicBlends as unknown);

const EpiplexityLabApp = () => {
  const parsed = useMemo(() => parsedCorpus, []);
  const { playback, play, stop } = useMidiRollPlayback();

  if (parsed.status === "error") {
    return (
      <main className="rhythm-blend-page rhythm-blend-page--error">
        <h1>Harmony listening data could not be loaded</h1>
        <p>The versioned Haskell corpus failed its checked browser boundary:</p>
        <ul>
          {parsed.errors.map((error) => (
            <li key={error}>{error}</li>
          ))}
        </ul>
        <a href="/">Return to harmonic analyzer</a>
      </main>
    );
  }

  const collectionSequence = harmonyCollectionToMidiRoll(
    parsed.corpus.searches.map((search) =>
      harmonyResultToMidiRoll(search, search.results[0], search.bpm),
    ),
  );
  const collectionActive = isActiveSequence(playback, collectionSequence.id);

  return (
    <main className="rhythm-blend-page epiplexity-lab">
      <header className="rhythm-hero epiplexity-hero">
        <nav aria-label="Breadcrumb">
          <a href="/">Harmonic analyzer</a>
          <span aria-hidden="true">/</span>
          <span>Epiplexity listening lab</span>
        </nav>
        <nav className="lab-domain-nav" aria-label="Listening domains">
          <a href="/epiplexity/rhythm">Rhythm</a>
          <a href="/epiplexity" aria-current="page">Harmony</a>
          <a href="/epiplexity/modulation">Geometric modulation</a>
          <a href="/epiplexity/structural">Structural modulation</a>
          <a href="/epiplexity/learnable-modulation">Learnable novelty</a>
          <a href="/epiplexity/ten-chord-bo">Ten-chord BO</a>
          <a href="/epiplexity/fixed-cardinality-random">Cardinality random</a>
          <a href="/epiplexity/factorial">Pitch × rhythm</a>
        </nav>
        <p className="rhythm-hero__kicker">Functional harmony · exact registered voices</p>
        <h1>Hear what epiplexity tracks through functional chord motion</h1>
        <p className="rhythm-hero__lede">
          Eight searches cover triads, sevenths, five-note extensions, borrowed harmony, and
          unequal source/target cardinality. Every result holds the key, tempo, instrument, and
          six-bar form constant: source twice, two distinct registered-voice path frames, then
          target twice.
        </p>
        <div className="rhythm-hero__actions">
          <button
            type="button"
            onClick={() => void play(collectionSequence)}
            disabled={collectionActive}
          >
            Play lowest result from all eight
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

      <section className="rhythm-card-grid rhythm-card-grid--midi" aria-label="Harmony searches">
        {parsed.corpus.searches.map((search) => (
          <HarmonySearchView
            key={search.id}
            search={search}
            playback={playback}
            play={play}
            stop={stop}
          />
        ))}
      </section>

      <footer className="rhythm-method-note">
        <h2>Controlled listening method</h2>
        <p>
          Haskell ranks all checked exact-displacement candidates by reservoir epiplexity,
          partitions their empirical order into eight equal-count strata, and chooses the lowest
          endpoint-fit cost inside each stratum. Blind order conceals rank and score; adjacent A/B
          playback makes local comparisons without changing the source, target, tempo, register
          policy, sustained drawbar-organ voice, or six-bar grammar.
        </p>
      </footer>
    </main>
  );
};

export default EpiplexityLabApp;
