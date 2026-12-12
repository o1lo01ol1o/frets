import fs from "node:fs";
import { createServer } from "vite";

const server = await createServer({ server: { middlewareMode: true }, appType: "custom" });
try {
  const { parseLearnableModulationCorpus } = await server.ssrLoadModule(
    "/src/epiplexity/learnableModulationData.ts",
  );
  const { learnablePlaybackVoices, learnableResultToMidiRoll } = await server.ssrLoadModule(
    "/src/epiplexity/learnableModulationMidiRoll.ts",
  );
  const corpusPath = process.argv[2] ?? "src/generated/learnableModulations.json";
  const raw = JSON.parse(fs.readFileSync(corpusPath, "utf8"));
  const clone = () => structuredClone(raw);
  const cases = [
    ["valid", raw, true],
    ["schema", (() => { const x=clone(); x.schemaVersion=2; return x; })(), false],
    ["observer-fingerprint", (() => { const x=clone(); x.observerFingerprint+="-mixed"; return x; })(), false],
    ["relation-fingerprint", (() => { const x=clone(); x.relationFingerprint+="-mixed"; return x; })(), false],
    ["sample-budget", (() => { const x=clone(); x.experiment.samplesPerCandidate=47; return x; })(), false],
    ["generated-bpm", (() => { const x=clone(); x.experiment.bpm=73; return x; })(), false],
    ["unknown-schema-key", (() => { const x=clone(); x.unversioned=true; return x; })(), false],
    ["rank-strata", (() => { const x=clone(); x.experiment.selectedRanks[8]=15; return x; })(), false],
    ["non-finite-score", (() => { const x=clone(); x.results[0].meanLearnableBits=Infinity; return x; })(), false],
    ["aggregate-mismatch", (() => { const x=clone(); x.results[0].meanLearnableBits+=1; return x; })(), false],
    ["spectral-mismatch", (() => { const x=clone(); x.results[0].ensemble[0].learnableBits+=1; return x; })(), false],
    ["seed-order", (() => { const x=clone(); x.results[0].ensemble[1].seed=0; return x; })(), false],
    ["singular-order", (() => { const x=clone(); x.results[0].ensemble[0].singularValues.reverse(); return x; })(), false],
    ["singular-count", (() => { const x=clone(); x.results[0].ensemble[0].singularValues.pop(); return x; })(), false],
    ["singular-overflow", (() => { const x=clone(); x.results[0].ensemble[0].singularValues[0]=Number.MAX_VALUE; return x; })(), false],
    ["aggregate-overflow", (() => { const x=clone(); x.results[0].ensemble.forEach(member=>{member.learnableBits=1e308; member.residualMeanSquare=1e308}); x.results[0].meanLearnableBits=1e308; x.results[0].stdLearnableBits=0; x.results[0].meanResidualSquare=1e308; return x; })(), false],
    ["path-length", (() => { const x=clone(); x.results[0].path.chords.pop(); return x; })(), false],
    ["chord-cardinality", (() => { const x=clone(); x.results[0].path.chords[0].cardinality=4; return x; })(), false],
    ["pitch-order", (() => { const x=clone(); x.results[0].path.chords[0].pitchClasses.reverse(); return x; })(), false],
    ["adjacent-duplicate", (() => { const x=clone(); x.results[0].path.chords[1]=structuredClone(x.results[0].path.chords[0]); return x; })(), false],
    ["transition-endpoint", (() => { const x=clone(); x.results[0].path.transitions[0].target.pitchClasses[0]=(x.results[0].path.transitions[0].target.pitchClasses[0]+1)%12; x.results[0].path.transitions[0].target.pitchClasses.sort((a,b)=>a-b); return x; })(), false],
    ["association-count", (() => { const x=clone(); x.results[0].path.transitions[1].quantumAssociationCount+=1; return x; })(), false],
    ["duplicate-association", (() => { const x=clone(); const t=x.results[0].path.transitions.find(edge=>edge.quantumAssociations.length>0); t.quantumAssociations.push(structuredClone(t.quantumAssociations[0])); t.quantumAssociationCount+=1; return x; })(), false],
    ["source-containment", (() => { const x=clone(); const a=x.results[0].path.transitions.flatMap(t=>t.quantumAssociations)[0]; a.quantumPitchClasses=a.quantumPitchClasses.filter(p=>p!==a.sourceSupport[0]); return x; })(), false],
    ["target-pivot", (() => { const x=clone(); const a=x.results[0].path.transitions.flatMap(t=>t.quantumAssociations)[0]; a.targetPivotSupport=structuredClone(a.sourceSupport); return x; })(), false],
    ["quantum-invariance", (() => { const x=clone(); const a=x.results[0].path.transitions.flatMap(t=>t.quantumAssociations)[0]; a.quantumPitchClasses=a.quantumPitchClasses.slice(0,-1); return x; })(), false],
    ["candidate-index", (() => { const x=clone(); const generated=x.results.find(r=>r.origin.kind==="canonical-generated"); generated.origin.candidateIndex=x.experiment.candidateSpaceCardinality; return x; })(), false],
    ["wrong-in-range-index", (() => { const x=clone(); const generated=x.results.find(r=>r.origin.kind==="canonical-generated"); generated.origin.candidateIndex="0"; return x; })(), false],
    ["swapped-result-paths", (() => { const x=clone(); [x.results[2].path,x.results[3].path]=[x.results[3].path,x.results[2].path]; return x; })(), false],
    ["relabeled-control-origin", (() => { const x=clone(); x.results[0].origin.kind="circle-of-fifths-control"; return x; })(), false],
    ["removed-exact-witness", (() => { const x=clone(); const transition=x.results[0].path.transitions.find(edge=>edge.quantumAssociationCount>0); transition.quantumAssociations.pop(); transition.quantumAssociationCount-=1; return x; })(), false],
    ["noncanonical-path", (() => { const x=clone(); const result=x.results.find(r=>r.origin.kind==="canonical-generated" && r.path.transitions.every(t=>t.quantumAssociationCount===0)); const transpose=s=>s.map(p=>(p+1)%12).sort((a,b)=>a-b); result.path.chords.forEach(chord=>{chord.pitchClasses=transpose(chord.pitchClasses)}); result.path.transitions.forEach(edge=>{edge.source.pitchClasses=transpose(edge.source.pitchClasses); edge.target.pitchClasses=transpose(edge.target.pitchClasses)}); return x; })(), false],
    ["duplicate-path", (() => { const x=clone(); x.results[3].path=structuredClone(x.results[2].path); return x; })(), false],
    ["wrong-rank", (() => { const x=clone(); x.results[8].rank=15; return x; })(), false],
    ["score-order", (() => { const x=clone(); x.results[8].meanLearnableBits=x.results[7].meanLearnableBits+1; x.results[8].ensemble=structuredClone(x.results[7].ensemble); return x; })(), false],
  ];
  for (const [name, value, expected] of cases) {
    const result = parseLearnableModulationCorpus(value);
    if (result.ok !== expected) {
      throw new Error(`${name}: expected ok=${expected}, got ${result.ok}${result.ok ? "" : `\n${result.errors.join("\n")}`}`);
    }
  }

  const parsed = parseLearnableModulationCorpus(raw);
  if (!parsed.ok) throw new Error(`valid corpus failed playback verification:\n${parsed.errors.join("\n")}`);
  for (const result of parsed.value.results) {
    const roll = learnableResultToMidiRoll(parsed.value, result, parsed.value.experiment.bpm);
    const quarterSeconds = 60 / parsed.value.experiment.bpm;
    if (roll.chordCount !== 6 || result.path.chords.length !== 6) throw new Error(`${result.id}: expected six playback chords`);
    if (Math.abs(roll.sequence.totalSeconds - 6 * quarterSeconds) > 1e-9) throw new Error(`${result.id}: total duration is not six quarter notes`);
    const onsets = [...new Set(roll.sequence.events.map(({ onsetSeconds }) => onsetSeconds))];
    if (onsets.length !== 6 || onsets.some((onset, index) => Math.abs(onset - index * quarterSeconds) > 1e-9)) throw new Error(`${result.id}: chord onsets are not quarter-note spaced`);
    if (roll.sequence.events.some(({ durationSeconds }) => Math.abs(durationSeconds - quarterSeconds) > 1e-9)) throw new Error(`${result.id}: a note is not one quarter note long`);
    for (const chord of result.path.chords) {
      const voices = learnablePlaybackVoices(chord);
      const support = [...new Set(voices.map(({ midi }) => midi % 12))].sort((a,b)=>a-b);
      if (support.join(",") !== chord.pitchClasses.join(",") || voices.some(({ midi }) => midi < 0 || midi > 127)) throw new Error(`${result.id}: playback realization changed pitch-class support`);
    }
  }
  console.log(`LEARNABLE_PARSER_CASES_PASSED=${cases.length}`);
  console.log("LEARNABLE_PLAYBACK_FORM=6 quarter-note chords; every support sounded exactly once");
} finally {
  await server.close();
}
