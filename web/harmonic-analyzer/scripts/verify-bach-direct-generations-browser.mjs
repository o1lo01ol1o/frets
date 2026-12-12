import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { createRequire } from "node:module";
import { chromium } from "playwright";
import { createServer } from "vite";

const require = createRequire(import.meta.url);
const axePath = require.resolve("axe-core/axe.min.js");
const vite = await createServer({ appType: "spa", server: { host: "127.0.0.1", port: 0, strictPort: false } });
await vite.listen();
const address = vite.httpServer?.address();
if (!address || typeof address === "string") throw new Error("Vite did not expose a verification port");
const cache = path.join(os.homedir(), "Library", "Caches", "ms-playwright");
const installed = fs.existsSync(cache)
  ? fs.readdirSync(cache).filter((entry) => entry.startsWith("chromium-")).sort().reverse().map((entry) => path.join(cache, entry, "chrome-mac", "Chromium.app", "Contents", "MacOS", "Chromium")).find(fs.existsSync)
  : undefined;
const browser = await chromium.launch({ headless: true, executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE || installed });
try {
  for (const config of [
    { name: "desktop-light", viewport: { width: 1440, height: 1000 }, colorScheme: "light" },
    { name: "mobile-dark", viewport: { width: 390, height: 844 }, colorScheme: "dark" },
  ]) {
    const context = await browser.newContext({ viewport: config.viewport, colorScheme: config.colorScheme, reducedMotion: "reduce" });
    const page = await context.newPage();
    const errors = [];
    page.on("console", (message) => { if (message.type() === "error") errors.push(message.text()); });
    page.on("pageerror", (error) => errors.push(error.message));
    await page.goto(`http://127.0.0.1:${address.port}/epiplexity/bach-direct-generations`, { waitUntil: "networkidle" });
    await page.getByRole("heading", { level: 1, name: "BWV 772 direct-epiplexity continuations" }).waitFor();
    if (await page.getByText("Direct-CNN Bach generations could not be loaded").count()) throw new Error(`${config.name}: parser error state rendered`);
    if (await page.locator(".bach-recent-result").count() !== 23) throw new Error(`${config.name}: expected 23 candidate cards`);
    if (await page.locator(".bach-cem-piano-roll").count() !== 23) throw new Error(`${config.name}: expected 23 visible piano rolls`);
    if (await page.getByText("reporting-nondominated", { exact: true }).count() !== 9) throw new Error(`${config.name}: expected nine reporting-nondominated labels`);
    if (await page.getByRole("checkbox", { name: "Blind result order" }).count()) throw new Error(`${config.name}: blind controls should not exist`);
    if (await page.getByRole("button", { name: /Reveal scores/i }).count()) throw new Error(`${config.name}: reveal controls should not exist`);
    if (await page.getByRole("button", { name: /^Play candidate / }).count() !== 23) throw new Error(`${config.name}: expected 23 play controls`);
    const overflow = await page.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
    if (overflow > 1) throw new Error(`${config.name}: horizontal overflow is ${overflow}px`);
    await page.addScriptTag({ path: axePath });
    const audit = await page.evaluate(async () => globalThis.axe.run(document, { runOnly: { type: "tag", values: ["wcag2a", "wcag2aa", "wcag21aa", "wcag22aa"] } }));
    const serious = audit.violations.filter((violation) => ["serious", "critical"].includes(violation.impact ?? ""));
    if (serious.length) throw new Error(`${config.name}: ${serious.map((violation) => violation.id).join(",")}`);
    if (errors.length) throw new Error(`${config.name}: ${errors.join(" | ")}`);
    await context.close();
  }
  console.log("Direct-CNN Bach browser: desktop/mobile show 23 playable unblinded candidates; accessibility and overflow probes passed");
} finally {
  await browser.close();
  await vite.close();
}
