import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { createRequire } from "node:module";
import { chromium } from "playwright";
import { createServer } from "vite";

const require = createRequire(import.meta.url);
const axePath = require.resolve("axe-core/axe.min.js");
const raw = JSON.parse(fs.readFileSync("src/generated/bachV8ZeroRestMatched.json", "utf8"));
const firstControlId = raw.candidates[1].candidateId;
const vite = await createServer({
  appType: "spa",
  server: { host: "127.0.0.1", port: 0, strictPort: false },
});
await vite.listen();
const address = vite.httpServer?.address();
if (!address || typeof address === "string") throw new Error("Vite did not expose a verification port");
const baseUrl = `http://127.0.0.1:${address.port}`;

const chromiumCache = path.join(os.homedir(), "Library", "Caches", "ms-playwright");
const installedChromium = fs.existsSync(chromiumCache)
  ? fs.readdirSync(chromiumCache)
    .filter((entry) => entry.startsWith("chromium-"))
    .sort()
    .reverse()
    .map((entry) => path.join(chromiumCache, entry, "chrome-mac", "Chromium.app", "Contents", "MacOS", "Chromium"))
    .find(fs.existsSync)
  : undefined;
const browser = await chromium.launch({
  headless: true,
  executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE || installedChromium,
});
const failures = [];
let passed = 0;
const probe = async (name, action) => {
  try {
    await action();
    passed += 1;
  } catch (error) {
    failures.push(`${name}: ${error instanceof Error ? error.message : String(error)}`);
  }
};

try {
  for (const configuration of [
    { name: "desktop-light", viewport: { width: 1440, height: 1000 }, colorScheme: "light", forcedColors: "none" },
    { name: "mobile-dark", viewport: { width: 390, height: 844 }, colorScheme: "dark", forcedColors: "none" },
    { name: "desktop-forced-colors", viewport: { width: 1280, height: 900 }, colorScheme: "light", forcedColors: "active" },
  ]) {
    const context = await browser.newContext({
      viewport: configuration.viewport,
      colorScheme: configuration.colorScheme,
      reducedMotion: "reduce",
      forcedColors: configuration.forcedColors,
    });
    const page = await context.newPage();
    const runtimeErrors = [];
    page.on("console", (message) => {
      if (message.type() === "error") runtimeErrors.push(message.text());
    });
    page.on("pageerror", (error) => runtimeErrors.push(error.message));
    page.on("response", (response) => {
      if (response.status() >= 400) runtimeErrors.push(`${response.status()} ${response.url()}`);
    });

    await probe(`${configuration.name} route and complete selector`, async () => {
      await page.goto(`${baseUrl}/epiplexity/bach-v8-zero-rest`, { waitUntil: "networkidle" });
      await page.getByRole("heading", { level: 1, name: "Hear the zero-rest matched cohort" }).waitFor();
      if (await page.getByText("Zero-rest matched generations could not be loaded").count()) throw new Error("strict parser rendered its error state");
      if (await page.locator('a[aria-current="page"]', { hasText: "Zero-rest cohort" }).count() !== 1) throw new Error("current route link is not unique");
      const candidateSelect = page.getByRole("combobox", { name: "Continuation", exact: true });
      if (await candidateSelect.locator("option").count() !== 49) throw new Error(`expected 49 complete excerpts, found ${await candidateSelect.locator("option").count()}`);
      if (await page.getByRole("heading", { level: 2, name: "Actual Bach reference" }).count() !== 1) throw new Error("actual Bach was not the initial reference");
      if (await page.locator(".zero-rest-piano-roll").count() !== 1) throw new Error("master-detail view must render exactly one piano roll");
      if (await page.locator(".zero-rest-score-tile").count() !== 4) throw new Error("opened observer scores are incomplete");
    });

    await probe(`${configuration.name} selection updates the one playable roll`, async () => {
      await page.getByRole("combobox", { name: "Continuation", exact: true }).selectOption(firstControlId);
      await page.getByRole("heading", { level: 2, name: "Matched control 01" }).waitFor();
      if (await page.getByText(firstControlId, { exact: true }).count() !== 1) throw new Error("selected candidate identity did not update");
      if (await page.getByRole("button", { name: "Play Matched control 01" }).count() !== 1) throw new Error("selected candidate does not have one play action");
      if (await page.getByRole("button", { name: "Play Bach reference" }).count() !== 1) throw new Error("A/B reference playback is unavailable");
      if (await page.locator(".zero-rest-piano-roll").count() !== 1) throw new Error("selection accumulated piano rolls instead of replacing the detail fiber");
    });

    await probe(`${configuration.name} transport reports playback and stops`, async () => {
      await page.getByRole("button", { name: "Play Matched control 01" }).click();
      await page.waitForFunction(() => /Opening|Playing/.test(document.querySelector('[role="status"]')?.textContent ?? ""), null, { timeout: 10000 });
      await page.getByRole("button", { name: "Stop playback" }).click();
      await page.waitForFunction(() => document.querySelector('[role="status"]')?.textContent?.startsWith("Ready."), null, { timeout: 10000 });
    });

    await probe(`${configuration.name} responsive workbench and no overflow`, async () => {
      const observation = await page.locator(".zero-rest-observation").boundingBox();
      const detail = await page.locator(".zero-rest-detail").boundingBox();
      if (!observation || !detail) throw new Error("workbench panels are not rendered");
      if (configuration.name === "desktop-light" && observation.x >= detail.x) throw new Error("desktop master column is not beside the detail");
      if (configuration.name === "mobile-dark" && observation.y <= detail.y) throw new Error("mobile observation panel should follow the playable detail");
      if (configuration.name === "desktop-forced-colors") {
        const swatches = await page.evaluate(() => {
          const source = getComputedStyle(document.querySelector(".zero-rest-swatch--source"));
          const continuation = getComputedStyle(document.querySelector(".zero-rest-swatch--continuation"));
          return {
            source: [source.backgroundColor, source.borderRadius],
            continuation: [continuation.backgroundColor, continuation.borderRadius],
          };
        });
        if (swatches.source.join("|") === swatches.continuation.join("|")) throw new Error("forced-colors source and continuation keys are indistinguishable");
      }
      const overflow = await page.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
      if (overflow > 1) throw new Error(`horizontal overflow is ${overflow}px`);
    });

    await probe(`${configuration.name} accessibility, console, and HTTP`, async () => {
      await page.addScriptTag({ path: axePath });
      const audit = await page.evaluate(async () => globalThis.axe.run(document, {
        runOnly: { type: "tag", values: ["wcag2a", "wcag2aa", "wcag21aa", "wcag22aa"] },
      }));
      const serious = audit.violations.filter((violation) => ["serious", "critical"].includes(violation.impact ?? ""));
      if (serious.length) {
        throw new Error(serious.map((violation) => `${violation.id}:${violation.nodes.map((node) => node.target.join(" ")).join("|")}`).join(","));
      }
      if (runtimeErrors.length) throw new Error(runtimeErrors.join(" | "));
    });

    const screenshotDirectory = process.env.BROWSER_SCREENSHOT_DIR;
    if (screenshotDirectory) {
      fs.mkdirSync(screenshotDirectory, { recursive: true });
      await page.screenshot({ path: path.join(screenshotDirectory, `bach-v8-zero-rest-${configuration.name}.png`), fullPage: true });
    }
    await context.close();
  }

  const keyboardContext = await browser.newContext({ viewport: { width: 900, height: 760 }, colorScheme: "light" });
  const keyboardPage = await keyboardContext.newPage();
  await probe("keyboard candidate and playback controls expose focus", async () => {
    await keyboardPage.goto(`${baseUrl}/epiplexity/bach-v8-zero-rest`, { waitUntil: "networkidle" });
    const selector = keyboardPage.getByRole("combobox", { name: "Continuation", exact: true });
    await selector.focus();
    let focus = await selector.evaluate((element) => [getComputedStyle(element).outlineStyle, getComputedStyle(element).outlineWidth]);
    if (focus[0] === "none" || focus[1] === "0px") throw new Error("candidate selector lacks visible focus");
    const play = keyboardPage.getByRole("button", { name: "Play Actual Bach reference" });
    await play.focus();
    focus = await play.evaluate((element) => [getComputedStyle(element).outlineStyle, getComputedStyle(element).outlineWidth]);
    if (focus[0] === "none" || focus[1] === "0px") throw new Error("play action lacks visible focus");
  });
  await keyboardContext.close();

  if (failures.length) throw new Error(`${failures.join("\n")}\n${passed} probes passed before failure`);
  console.log(`Bach V8 zero-rest browser: ${passed} probes passed across desktop, mobile, audio, keyboard, and accessibility contexts`);
} finally {
  await browser.close();
  await vite.close();
}
