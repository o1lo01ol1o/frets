import fs from "node:fs";
import { createServer } from "vite";

const corpusPath = process.argv[2] ?? "src/generated/bachV8ZeroRestMatched.json";
const raw = JSON.parse(fs.readFileSync(corpusPath, "utf8"));
const clone = (value) => structuredClone(value);
const server = await createServer({ server: { middlewareMode: true }, appType: "custom" });

try {
  const { parseBachV8ZeroRestCorpus } = await server.ssrLoadModule(
    "/src/epiplexity/bachV8ZeroRestSchema.ts",
  );
  const { bachV8ZeroRestCandidateToMidiRoll } = await server.ssrLoadModule(
    "/src/epiplexity/bachV8ZeroRestMidiRoll.ts",
  );

  const cases = [
    ["valid", raw, true],
    ["kind drift", Object.assign(clone(raw), { kind: "drift" }), false],
    ["missing control", (() => { const value = clone(raw); value.candidates.pop(); return value; })(), false],
    ["condition drift", (() => { const value = clone(raw); value.condition.generatedRestRows = 1; return value; })(), false],
    ["source digest drift", (() => { const value = clone(raw); value.evidence.cohortSha256 = "0".repeat(64); return value; })(), false],
    ["candidate identity drift", (() => { const value = clone(raw); value.candidates[1].candidateId += "-drift"; return value; })(), false],
    ["observer rank drift", (() => { const value = clone(raw); value.candidates[1].observers.validation.trainedRank = 49; return value; })(), false],
    ["nonfinite score", (() => { const value = clone(raw); value.candidates[1].observers.guidance.trainedBits = null; return value; })(), false],
    ["generated rest", (() => {
      const value = clone(raw);
      const span = value.candidates[1].score.voices.flatMap((voice) => voice.spans).find((candidate) => Number(candidate.onset.numerator) / Number(candidate.onset.denominator) >= 2);
      span.cell = { kind: "rest" };
      return value;
    })(), false],
    ["suffix pitch with stale payload digest", (() => {
      const value = clone(raw);
      const span = value.candidates[1].score.voices[0].spans.find((candidate) => candidate.cell.kind === "sounded" && Number(candidate.onset.numerator) / Number(candidate.onset.denominator) >= 2);
      span.cell.pitch += 1;
      return value;
    })(), false],
    ["suffix duration with stale payload digest", (() => {
      const value = clone(raw);
      const span = value.candidates[1].score.voices[0].spans.find((candidate) => Number(candidate.onset.numerator) / Number(candidate.onset.denominator) >= 2);
      span.duration.numerator = "2";
      span.duration.text = "2/16";
      return value;
    })(), false],
    ["diagnostics with stale payload digest", (() => { const value = clone(raw); value.candidates[1].diagnostics.pitchRange += 1; return value; })(), false],
    ["copied score with stale payload digest", (() => { const value = clone(raw); value.candidates[2].score = clone(value.candidates[1].score); return value; })(), false],
    ["invalid MIDI pitch", (() => {
      const value = clone(raw);
      const span = value.candidates[1].score.voices[0].spans.find((candidate) => candidate.cell.kind === "sounded");
      span.cell.pitch = 128;
      return value;
    })(), false],
    ["prefix mismatch", (() => {
      const value = clone(raw);
      const span = value.candidates[1].score.voices[0].spans.find((candidate) => candidate.cell.kind === "sounded" && Number(candidate.onset.numerator) / Number(candidate.onset.denominator) < 2);
      span.cell.pitch += 1;
      return value;
    })(), false],
    ["source rational metadata drift", (() => { const value = clone(raw); delete value.source.prefixExtent.text; return value; })(), false],
    ["unknown candidate field", (() => { const value = clone(raw); value.candidates[1].listenerScore = 1; return value; })(), false],
  ];

  for (const [name, value, expected] of cases) {
    const result = await parseBachV8ZeroRestCorpus(value);
    if (result.ok !== expected) {
      throw new Error(`${name}: expected ok=${expected}, got ${result.ok}${result.ok ? "" : ` (${result.errors.join("; ")})`}`);
    }
  }

  const parsed = await parseBachV8ZeroRestCorpus(raw);
  if (!parsed.ok) throw new Error(parsed.errors.join("\n"));
  const { candidates } = parsed.value;
  if (candidates.length !== 49) throw new Error(`expected 49 candidates, got ${candidates.length}`);
  if (candidates.filter((candidate) => candidate.kind === "control").length !== 48) throw new Error("expected all 48 controls");
  const actual = candidates[0];
  if (actual.kind !== "actual") throw new Error("actual Bach is not pinned first");
  if (actual.observers.guidance.trainedRank !== 1 || actual.observers.validation.trainedRank !== 1) throw new Error("actual Bach lost trained rank one");
  if (actual.observers.guidance.initializedRank !== 12 || actual.observers.validation.initializedRank !== 12) throw new Error("actual Bach initialized rank drifted");

  for (const candidate of candidates) {
    const roll = bachV8ZeroRestCandidateToMidiRoll(candidate, 96);
    if (Math.abs(roll.sequence.totalSeconds - 7.5) > 1e-9) throw new Error(`${candidate.candidateId}: unexpected playback duration`);
    if (Math.abs(roll.sourceTotalSeconds - 5) > 1e-9) throw new Error(`${candidate.candidateId}: unexpected source duration`);
    if (!roll.sequence.events.some((event) => event.onsetSeconds < roll.sourceTotalSeconds)) throw new Error(`${candidate.candidateId}: source prefix is silent`);
    if (!roll.sequence.events.some((event) => event.onsetSeconds >= roll.sourceTotalSeconds)) throw new Error(`${candidate.candidateId}: continuation is silent`);
    if (new Set(roll.sequence.events.map((event) => event.midiChannel)).size !== 2) throw new Error(`${candidate.candidateId}: stable two-voice MIDI channels were not preserved`);
    const secondsPerWhole = 2.5;
    const expectedEvents = candidate.score.voices.flatMap((voice) => voice.spans.flatMap((span) => span.cell.kind === "rest" ? [] : [{
      pitch: span.cell.pitch,
      onsetSeconds: span.onset.value * secondsPerWhole,
      durationSeconds: span.duration.value * secondsPerWhole,
      midiChannel: voice.voice,
      velocity: 95,
    }]));
    if (roll.sequence.events.length !== expectedEvents.length) throw new Error(`${candidate.candidateId}: MIDI event count disagrees with sounded score spans`);
    roll.sequence.events.forEach((event, index) => {
      const expected = expectedEvents[index];
      if (
        event.midiNotes.length !== 1
        || event.midiNotes[0] !== expected.pitch
        || Math.abs(event.onsetSeconds - expected.onsetSeconds) > 1e-12
        || Math.abs(event.durationSeconds - expected.durationSeconds) > 1e-12
        || event.midiChannel !== expected.midiChannel
        || event.velocity !== expected.velocity
      ) throw new Error(`${candidate.candidateId}: MIDI event ${index} disagrees with its checked score span`);
    });
    const finalEndpoint = Math.max(...roll.sequence.events.map((event) => event.onsetSeconds + event.durationSeconds));
    if (Math.abs(finalEndpoint - roll.sequence.totalSeconds) > 1e-12) throw new Error(`${candidate.candidateId}: MIDI events do not reach the declared score endpoint`);
  }

  console.log("Bach V8 zero-rest parser: 49/49 playable excerpts, exact matched suffix, source and adversarial drift checks passed");
} finally {
  await server.close();
}
