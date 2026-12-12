import fs from "node:fs";
import { createServer } from "vite";

const server = await createServer({ server: { middlewareMode: true }, appType: "custom" });
try {
  const { parseStructuralModulationCorpus } = await server.ssrLoadModule(
    "/src/epiplexity/structuralModulationData.ts",
  );
  const { structuralPlaybackChords, structuralResultToMidiRoll } = await server.ssrLoadModule(
    "/src/epiplexity/structuralModulationMidiRoll.ts",
  );
  const raw = JSON.parse(fs.readFileSync("src/generated/structuralModulations.json", "utf8"));
  const clone = () => structuredClone(raw);
  const cases = [
    ["valid", raw, true],
    ["schema", Object.assign(clone(), { schemaVersion: 2 }), false],
    ["modulator", (() => { const x=clone(); x.searches[0].results[0].modulator.translation=7; return x; })(), false],
    ["scale", (() => { const x=clone(); x.searches[0].results[0].source.scale=[0,1,4,5,7,9,11]; return x; })(), false],
    ["cadence", (() => { const x=clone(); x.searches[0].results[0].cadence.degrees=["I"]; return x; })(), false],
    ["quantum-seed", (() => { const x=clone(); x.searches[0].results[0].quantum.seed=[0,6]; return x; })(), false],
    ["stage-order", (() => { const x=clone(); const f=x.searches[0].results[0].frames; [f[0],f[1]]=[f[1],f[0]]; return x; })(), false],
    ["repeated-harmony", (() => { const x=clone(); const f=x.searches[0].results[0].frames; f[1].expectedSupport=structuredClone(f[0].expectedSupport); f[1].voices=structuredClone(f[0].voices); return x; })(), false],
    ["duplicate-probe", (() => { const x=clone(); x.searches[0].results[0].structuralProbes[1].probe=x.searches[0].results[0].structuralProbes[0].probe; return x; })(), false],
    ["non-finite-score", (() => { const x=clone(); x.searches[0].results[0].structuralScore=Infinity; return x; })(), false],
    ["support-corruption", (() => { const x=clone(); x.searches[0].results[0].frames[0].voices[0].midi+=1; return x; })(), false],
    ["missing-tetrad-chain", (() => { const x=clone(); x.searches[1].results[0].tetradChain=null; return x; })(), false],
    ["missing-stratum", (() => { const x=clone(); x.searches[0].results.pop(); return x; })(), false],
  ];
  for (const [name, value, expected] of cases) {
    const result = parseStructuralModulationCorpus(value);
    if (result.ok !== expected) throw new Error(`${name}: expected ok=${expected}, got ${result.ok}`);
  }
  const parsed = parseStructuralModulationCorpus(raw);
  if (!parsed.ok) throw new Error("valid structural corpus failed playback verification");
  for (const search of parsed.value.searches) for (const result of search.results) {
    const chords = structuralPlaybackChords(result);
    const roll = structuralResultToMidiRoll(search, result, search.bpm);
    const quarterSeconds = 60 / search.bpm;
    if (chords.length !== result.frames.length || roll.chordCount !== result.frames.length) {
      throw new Error(`${result.id}: playback must use each checked frame exactly once`);
    }
    if (Math.abs(roll.sequence.totalSeconds - chords.length * quarterSeconds) > 1e-9
      || roll.sequence.events.some(({ durationSeconds }) => Math.abs(durationSeconds - quarterSeconds) > 1e-9)) {
      throw new Error(`${result.id}: every chord must last exactly one quarter note`);
    }
    const onsets = [...new Set(roll.sequence.events.map(({ onsetSeconds }) => onsetSeconds))];
    if (onsets.length !== chords.length || onsets.some((onset, index) => Math.abs(onset - index * quarterSeconds) > 1e-9)) {
      throw new Error(`${result.id}: chord onsets must advance by one quarter note`);
    }
    const supports = chords.map((voices) => [...new Set(voices.map(({ midi }) => midi % 12))].sort((a, b) => a - b).join(","));
    if (supports.some((support, index) => index > 0 && supports[index - 1] === support)) {
      throw new Error(`${result.id}: playback repeats adjacent harmonic support`);
    }
  }
  console.log(`STRUCTURAL_PARSER_CASES_PASSED=${cases.length}`);
  console.log("STRUCTURAL_PLAYBACK_FORM=1,n,1; CHORD_DURATION=quarter-note");
} finally {
  await server.close();
}
