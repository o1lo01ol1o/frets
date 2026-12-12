import fs from "node:fs";
import { createServer } from "vite";

const server = await createServer({ server: { middlewareMode: true }, appType: "custom" });
try {
  const { parseDirectGenerations, directReportingNondominatedIds } = await server.ssrLoadModule("/src/epiplexity/bachDirectGenerationsData.ts");
  const { bachCandidateToMidiRoll } = await server.ssrLoadModule("/src/epiplexity/bachDurationWindowCemMidiRoll.ts");
  const raw = JSON.parse(fs.readFileSync("src/generated/bachDirectEpiplexityPilot.json", "utf8"));
  const parsed = parseDirectGenerations(raw);
  if (!parsed.ok) throw new Error(parsed.errors.join("\n"));
  if (parsed.value.candidates.length !== 23) throw new Error("expected 23 published candidates");
  if (directReportingNondominatedIds(parsed.value.candidates).size !== 9) throw new Error("expected nine reporting-nondominated candidates");
  for (const candidate of parsed.value.candidates) {
    if (candidate.temporalLength !== 46) throw new Error(`${candidate.candidateId}: wrong temporal length`);
    const roll = bachCandidateToMidiRoll({ percent: 50 }, candidate, 96);
    if (Math.abs(roll.sequence.totalSeconds - 7.5) > 1e-9) throw new Error(`${candidate.candidateId}: wrong playback duration`);
    if (!roll.sequence.events.some((event) => event.onsetSeconds < roll.sourceTotalSeconds)) throw new Error(`${candidate.candidateId}: source notes missing`);
    if (!roll.sequence.events.some((event) => event.onsetSeconds >= roll.sourceTotalSeconds)) throw new Error(`${candidate.candidateId}: continuation notes missing`);
  }
  const drift = structuredClone(raw);
  drift.publishedValidationFrontier[0].temporalLength = 45;
  if (parseDirectGenerations(drift).ok) throw new Error("temporal-length drift was accepted");
  const identityDrift = structuredClone(raw);
  identityDrift.publishedValidationFrontier[0].candidateId += "-drift";
  if (parseDirectGenerations(identityDrift).ok) throw new Error("candidate identity drift was accepted");
  console.log("Direct-CNN Bach parser: 23 playable candidates, nine reporting-nondominated, adversarial drift rejected");
} finally {
  await server.close();
}
