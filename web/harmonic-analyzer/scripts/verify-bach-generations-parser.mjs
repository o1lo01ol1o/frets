import fs from "node:fs";
import { createServer } from "vite";

const server = await createServer({ server: { middlewareMode: true }, appType: "custom" });
try {
  const {
    parseRecentBachGenerations,
    reportingNondominatedIds,
  } = await server.ssrLoadModule("/src/epiplexity/bachRecentGenerationsData.ts");
  const { bachCandidateToMidiRoll } = await server.ssrLoadModule(
    "/src/epiplexity/bachDurationWindowCemMidiRoll.ts",
  );
  const conditioned = JSON.parse(fs.readFileSync("src/generated/bachPrefixConditionedPilot.json", "utf8"));
  const tri = JSON.parse(fs.readFileSync("src/generated/bachTriObjectivePilot.json", "utf8"));
  const clone = (value) => structuredClone(value);
  const cases = [
    ["valid", conditioned, tri, true],
    ["conditioned experiment", Object.assign(clone(conditioned), { experiment: "drift" }), tri, false],
    ["conditioned provenance", (() => { const x = clone(conditioned); x.provenance.ensembleArtifactSha256 = "0".repeat(64); return x; })(), tri, false],
    ["conditioned objective", (() => { const x = clone(conditioned); x.search.conditionalUpdateBitsInObjective = true; return x; })(), tri, false],
    ["conditioned relation", (() => { const x = clone(conditioned); x.windows[0].relationFingerprint += "-drift"; return x; })(), tri, false],
    ["conditioned source", (() => { const x = clone(conditioned); x.source.voices[0].spans[0].cell.pitch = 128; return x; })(), tri, false],
    ["conditioned missing candidate",  (() => { const x = clone(conditioned); x.windows[0].published.pop(); return x; })(), tri, false],
    ["conditioned malformed trace", (() => { const x = clone(conditioned); x.windows[0].published[0].trace.pop(); return x; })(), tri, false],
    ["conditioned nonfinite metric", (() => { const x = clone(conditioned); x.windows[0].published[0].validation.utility = null; return x; })(), tri, false],
    ["tri experiment", conditioned, Object.assign(clone(tri), { experiment: "drift" }), false],
    ["tri audit provenance", conditioned, (() => { const x = clone(tri); x.provenance.auditArtifactSha256 = "0".repeat(64); return x; })(), false],
    ["tri scalar publication", conditioned, (() => { const x = clone(tri); x.policy.scalarizationUsedForPublication = true; return x; })(), false],
    ["tri island seed", conditioned, (() => { const x = clone(tri); x.islands[0].seed += 1; return x; })(), false],
    ["tri candidate identity", conditioned, (() => { const x = clone(tri); x.publishedValidationFrontier[0].candidateId += "-drift"; return x; })(), false],
    ["tri missing candidate",  conditioned, (() => { const x = clone(tri); x.publishedValidationFrontier.pop(); return x; })(), false],
    ["tri axis disagreement", conditioned, (() => { const x = clone(tri); x.publishedValidationFrontier[0].reporting.paretoAxes.genericFullScoreEpiplexityBits += 1; return x; })(), false],
    ["tri invalid score end", conditioned, (() => { const x = clone(tri); x.publishedValidationFrontier[0].score.end = { numerator: "4", denominator: "1", text: "4/1" }; return x; })(), false],
    ["tri invalid MIDI pitch", conditioned, (() => { const x = clone(tri); const spans = x.publishedValidationFrontier[0].score.voices[0].spans; spans.find((span) => span.cell.kind === "sounded").cell.pitch = 128; return x; })(), false],
    ["tri unknown candidate field", conditioned, (() => { const x = clone(tri); x.publishedValidationFrontier[0].listenerPreference = 1; return x; })(), false],
  ];

  for (const [name, conditionedValue, triValue, expected] of cases) {
    const result = parseRecentBachGenerations(conditionedValue, triValue);
    if (result.ok !== expected) {
      throw new Error(`${name}: expected ok=${expected}, got ${result.ok}${result.ok ? "" : ` (${result.errors.join("; ")})`}`);
    }
  }

  const parsed = parseRecentBachGenerations(conditioned, tri);
  if (!parsed.ok) throw new Error(parsed.errors.join("\n"));
  const robust = reportingNondominatedIds(parsed.triObjective.candidates);
  if (robust.size !== 7) throw new Error(`expected seven reporting-nondominated candidates, got ${robust.size}`);
  const all = [...parsed.conditioned.candidates, ...parsed.triObjective.candidates];
  if (new Set(all.map((candidate) => candidate.candidateId)).size !== 16) throw new Error("recent candidate IDs are not unique");
  for (const candidate of all) {
    const roll = bachCandidateToMidiRoll({ percent: 50 }, candidate, 96);
    if (Math.abs(roll.sequence.totalSeconds - 7.5) > 1e-9) throw new Error(`${candidate.candidateId}: unexpected playback duration`);
    if (roll.sequence.events.length === 0) throw new Error(`${candidate.candidateId}: empty playback`);
    if (!roll.sequence.events.some((event) => event.onsetSeconds < roll.sourceTotalSeconds)) throw new Error(`${candidate.candidateId}: source missing`);
    if (!roll.sequence.events.some((event) => event.onsetSeconds >= roll.sourceTotalSeconds)) throw new Error(`${candidate.candidateId}: continuation missing`);
  }
  console.log("Bach recent-generations parser: 16/16 candidates, 7 reporting-nondominated, adversarial cases rejected");
} finally {
  await server.close();
}
