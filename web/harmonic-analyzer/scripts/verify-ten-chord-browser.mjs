import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { createRequire } from "node:module";
import { chromium } from "playwright";
import { createServer } from "vite";

const require = createRequire(import.meta.url);
const axePath = require.resolve("axe-core/axe.min.js");
const vite = await createServer({
  appType: "spa",
  server: { host: "127.0.0.1", port: 0, strictPort: false },
});
await vite.listen();
const address = vite.httpServer?.address();
if (!address || typeof address === "string") throw new Error("Vite did not expose a verification port");
const baseUrl = `http://127.0.0.1:${address.port}`;
const findInstalledChromium = () => {
  const explicit = process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE;
  if (explicit && fs.existsSync(explicit)) return explicit;
  const cache = path.join(os.homedir(), "Library", "Caches", "ms-playwright");
  if (!fs.existsSync(cache)) return null;
  for (const directory of fs.readdirSync(cache).filter((entry) => entry.startsWith("chromium-")).sort().reverse()) {
    const executable = path.join(cache, directory, "chrome-mac", "Chromium.app", "Contents", "MacOS", "Chromium");
    if (fs.existsSync(executable)) return executable;
  }
  return null;
};
const browser = await chromium.launch({
  headless: true,
  executablePath: findInstalledChromium() ?? undefined,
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
    { name: "desktop-light", viewport: { width: 1440, height: 1000 }, colorScheme: "light" },
    { name: "mobile-dark", viewport: { width: 390, height: 844 }, colorScheme: "dark" },
  ]) {
    const context = await browser.newContext({
      viewport: configuration.viewport,
      colorScheme: configuration.colorScheme,
      reducedMotion: "reduce",
    });
    const page = await context.newPage();
    const runtimeErrors = [];
    page.on("console", (message) => { if (message.type() === "error") runtimeErrors.push(message.text()); });
    page.on("pageerror", (error) => runtimeErrors.push(error.message));
    page.on("response", (response) => { if (response.status() >= 400) runtimeErrors.push(`${response.status()} ${response.url()}`); });

    await probe(`${configuration.name} route and responsive layout`, async () => {
      await page.goto(`${baseUrl}/epiplexity/ten-chord-bo`, { waitUntil: "networkidle" });
      await page.getByRole("heading", { level: 1, name: "Compare Bayesian search with equal-budget random" }).waitFor();
      if (await page.locator('a[aria-current="page"]', { hasText: "Ten-chord BO" }).count() !== 1) throw new Error("current route link is not unique");
      if (await page.getByText("Ten-chord BO data could not be loaded").count()) throw new Error("strict parser rendered its error state");
      if (await page.getByRole("heading", { level: 2, name: /arm$/ }).count() !== 2) throw new Error("both experiment arms did not render");
      const overflow = await page.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
      if (overflow > 1) throw new Error(`horizontal overflow is ${overflow}px`);
    });

    await probe(`${configuration.name} default blind boundary and reveal`, async () => {
      await page.getByRole("button", { name: "Show 16 results" }).first().click();
      const firstResults = page.locator(".ten-chord-arm").first().locator("ol.rhythm-result-list > li");
      if (await firstResults.count() !== 16) throw new Error("sixteen blind finalists did not render");
      if (await firstResults.first().locator(".ten-chord-path > li").count() !== 10) {
        throw new Error("a rendered blind path does not contain exactly ten support cards");
      }
      if (!await page.getByRole("checkbox", { name: "Blind result order" }).first().isChecked()) throw new Error("blind ordering was not the default");
      await page.getByText("Scores and empirical positions are hidden. Listen before revealing them.").first().waitFor();
      const resultText = (await page.locator(".ten-chord-arm").first().locator(".ten-chord-result").allTextContents()).join(" ");
      if (/primary mean|primary seed|held-out seeds|residual MSE|arm rank|optimizer chart path cost/i.test(resultText)) {
        throw new Error("concealed result text leaks score, rank, uncertainty, residual, or optimizer diagnostics");
      }
      if (await page.locator(".ten-chord-arm").first().locator(".ten-chord-result details").count()) throw new Error("latent details remain exposed while blind");
      if (await page.locator(".ten-chord-arm").first().getByRole("group", { name: "Compare adjacent strata A/B" }).count()) throw new Error("ranked A/B controls remain exposed while blind");
      const accessibleLabels = await page.locator(".ten-chord-arm").first().locator("button, [aria-label]").evaluateAll((elements) =>
        elements.map((element) => element.getAttribute("aria-label") ??
          (element.tagName === "BUTTON" ? element.textContent ?? "" : "")));
      const accessibleSnapshot = await page.locator(".ten-chord-arm").first().ariaSnapshot();
      if (accessibleLabels.some((label) => /13\.\d|seed σ \d|residual MSE \d|arm rank \d|optimizer chart path cost/i.test(label)) ||
          /primary mean|primary seed|held-out seeds|residual MSE|arm rank|optimizer chart path cost/i.test(accessibleSnapshot)) {
        throw new Error("the computed accessibility tree leaks concealed score or diagnostics");
      }
      await page.getByRole("button", { name: "Reveal scores" }).first().click();
      if (await page.locator(".ten-chord-arm").first().locator(".ten-chord-diagnostics").count() !== 16) throw new Error("separate diagnostics did not appear after reveal");
      await page.locator(".ten-chord-arm").first().getByRole("group", { name: "Compare adjacent strata A/B" }).waitFor();
      await page.locator(".ten-chord-arm").first().getByText(/primary mean 13\./).first().waitFor();
    });

    await probe(`${configuration.name} individual and A/B playback have explicit stop feedback`, async () => {
      await page.getByRole("button", { name: "Play ten-chord candidate" }).first().click();
      await page.waitForFunction(() => /Opening|Playing/.test(document.querySelector('[role="status"]')?.textContent ?? ""), null, { timeout: 10000 });
      await page.getByRole("button", { name: "Stop" }).first().click();
      await page.getByText("10 quarter-note chords").first().waitFor();
      await page.getByRole("button", { name: "Compare adjacent strata 1 and 2" }).first().click();
      const stopComparison = page.getByRole("button", { name: "Stop adjacent A/B comparison 1 and 2" }).first();
      await stopComparison.waitFor({ timeout: 10000 });
      await page.waitForFunction(() => /Opening|Playing/.test(document.querySelector('[role="status"]')?.textContent ?? ""), null, { timeout: 10000 });
      await stopComparison.click();
      await page.getByRole("button", { name: "Compare adjacent strata 1 and 2" }).first().waitFor();
    });

    await probe(`${configuration.name} axe, console, and HTTP`, async () => {
      await page.addScriptTag({ path: axePath });
      const audit = await page.evaluate(async () => globalThis.axe.run(document, {
        runOnly: { type: "tag", values: ["wcag2a", "wcag2aa", "wcag21aa", "wcag22aa"] },
      }));
      const serious = audit.violations.filter((violation) => ["serious", "critical"].includes(violation.impact ?? ""));
      if (serious.length) throw new Error(serious.map((violation) => `${violation.id}:${violation.nodes.length}`).join(","));
      if (runtimeErrors.length) throw new Error(runtimeErrors.join(" | "));
    });

    const screenshotDirectory = process.env.BROWSER_SCREENSHOT_DIR;
    if (screenshotDirectory) await page.screenshot({ path: `${screenshotDirectory}/ten-chord-${configuration.name}.png`, fullPage: true });
    await context.close();
  }

  const keyboardContext = await browser.newContext({ viewport: { width: 900, height: 700 }, colorScheme: "light" });
  const keyboardPage = await keyboardContext.newPage();
  await probe("keyboard reachability and visible focus", async () => {
    await keyboardPage.goto(`${baseUrl}/epiplexity/ten-chord-bo`, { waitUntil: "networkidle" });
    const observations = [];
    for (let index = 0; index < 35; index += 1) {
      await keyboardPage.keyboard.press("Tab");
      observations.push(await keyboardPage.evaluate(() => {
        const active = document.activeElement;
        const style = active ? getComputedStyle(active) : null;
        return {
          text: active?.textContent?.trim() ?? "",
          href: active?.getAttribute("href") ?? "",
          outline: style?.outlineStyle ?? "none",
          width: style?.outlineWidth ?? "0px",
        };
      }));
    }
    if (!observations.some(({ href }) => href === "/epiplexity/ten-chord-bo")) throw new Error("keyboard did not reach current domain link");
    const show = observations.find(({ text }) => text.includes("Show 16 results"));
    if (!show) throw new Error("keyboard did not reach arm results disclosure");
    if (show.outline === "none" || show.width === "0px") throw new Error("results disclosure lacks visible focus");
    const disclosure = keyboardPage.getByRole("button", { name: "Show 16 results" }).first();
    await disclosure.focus();
    await keyboardPage.keyboard.press("Enter");
    const reveal = keyboardPage.getByRole("button", { name: "Reveal scores" }).first();
    await reveal.focus();
    const revealFocus = await reveal.evaluate((element) => {
      const style = getComputedStyle(element);
      return [style.outlineStyle, style.outlineWidth];
    });
    if (revealFocus[0] === "none" || revealFocus[1] === "0px") throw new Error("reveal control lacks visible keyboard focus");
    await keyboardPage.keyboard.press("Enter");
    const playButton = keyboardPage.getByRole("button", { name: "Play ten-chord candidate" }).first();
    await playButton.focus();
    const playFocus = await playButton.evaluate((element) => {
      const style = getComputedStyle(element);
      return [style.outlineStyle, style.outlineWidth];
    });
    if (playFocus[0] === "none" || playFocus[1] === "0px") throw new Error("play control lacks visible keyboard focus");
    await keyboardPage.keyboard.press("Enter");
    await keyboardPage.waitForFunction(() => /Opening|Playing/.test(document.querySelector('[role="status"]')?.textContent ?? ""), null, { timeout: 10000 });
    const stopButton = keyboardPage.getByRole("button", { name: "Stop" }).first();
    await stopButton.focus();
    const stopFocus = await stopButton.evaluate((element) => {
      const style = getComputedStyle(element);
      return [style.outlineStyle, style.outlineWidth];
    });
    if (stopFocus[0] === "none" || stopFocus[1] === "0px") throw new Error("stop control lacks visible keyboard focus");
    await keyboardPage.keyboard.press("Enter");
    await keyboardPage.waitForFunction(() => document.querySelector('[role="status"]')?.textContent?.includes("Ready"), null, { timeout: 10000 });
  });
  await keyboardContext.close();

  const forcedContext = await browser.newContext({
    viewport: { width: 800, height: 700 },
    forcedColors: "active",
    reducedMotion: "reduce",
  });
  const forcedPage = await forcedContext.newPage();
  await probe("forced colors, reduced motion, and overflow", async () => {
    await forcedPage.goto(`${baseUrl}/epiplexity/ten-chord-bo`, { waitUntil: "networkidle" });
    await forcedPage.getByRole("heading", { level: 1, name: "Compare Bayesian search with equal-budget random" }).waitFor();
    await forcedPage.getByRole("button", { name: "Show 16 results" }).first().click();
    const overflow = await forcedPage.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
    if (overflow > 1) throw new Error(`forced-colors horizontal overflow is ${overflow}px`);
    const forcedObservations = await forcedPage.evaluate(() => {
      const card = document.querySelector(".rhythm-card");
      const current = document.querySelector('.lab-domain-nav a[aria-current="page"]');
      const sample = document.querySelector(".rhythm-search__toggle");
      const probe = document.createElement("span");
      probe.style.color = "HighlightText";
      probe.style.backgroundColor = "Highlight";
      probe.style.border = "1px solid CanvasText";
      document.body.append(probe);
      const probeStyle = getComputedStyle(probe);
      const observation = {
        reduced: matchMedia("(prefers-reduced-motion: reduce)").matches,
        forced: matchMedia("(forced-colors: active)").matches,
        cardBorder: card ? getComputedStyle(card).borderStyle : "none",
        cardBorderColor: card ? getComputedStyle(card).borderColor : "",
        currentColor: current ? getComputedStyle(current).color : "",
        currentBackground: current ? getComputedStyle(current).backgroundColor : "",
        expectedCanvasText: probeStyle.borderColor,
        expectedHighlightText: probeStyle.color,
        expectedHighlight: probeStyle.backgroundColor,
        transitionDuration: sample ? getComputedStyle(sample).transitionDuration : "",
      };
      probe.remove();
      return observation;
    });
    if (!forcedObservations.reduced || !forcedObservations.forced) throw new Error("forced-color/reduced-motion contexts were not observed");
    if (forcedObservations.cardBorder === "none" ||
        forcedObservations.cardBorderColor !== forcedObservations.expectedCanvasText) {
      throw new Error("forced-colors CanvasText card boundary response is absent");
    }
    if (forcedObservations.currentBackground !== forcedObservations.expectedHighlight) {
      throw new Error(`forced-colors Highlight current-route background response is absent: ${JSON.stringify(forcedObservations)}`);
    }
    if (!forcedObservations.transitionDuration.includes("0.00001s") &&
        !forcedObservations.transitionDuration.includes("1e-05s")) {
      throw new Error(`reduced-motion transition response is absent: ${forcedObservations.transitionDuration}`);
    }
  });
  await forcedContext.close();

  const regressionContext = await browser.newContext({ viewport: { width: 1100, height: 800 }, colorScheme: "light" });
  const regressionPage = await regressionContext.newPage();
  const regressionErrors = [];
  regressionPage.on("pageerror", (error) => regressionErrors.push(error.message));
  regressionPage.on("response", (response) => { if (response.status() >= 400) regressionErrors.push(`${response.status()} ${response.url()}`); });
  await probe("six-chord parser and route regression", async () => {
    await regressionPage.goto(`${baseUrl}/epiplexity/learnable-modulation`, { waitUntil: "networkidle" });
    await regressionPage.getByRole("heading", { level: 1, name: "Hear harmonic surprise that a fixed observer can learn" }).waitFor();
    if (await regressionPage.getByText("Learnable modulation data could not be loaded").count()) throw new Error("six-chord parser rejected its corpus");
    await regressionPage.getByRole("button", { name: "Show 16 results" }).click();
    if (await regressionPage.locator("ol.rhythm-result-list > li").count() !== 16) throw new Error("six-chord route no longer renders sixteen results");
    if (regressionErrors.length) throw new Error(regressionErrors.join(" | "));
  });
  await regressionContext.close();
} finally {
  await browser.close();
  await vite.close();
}

console.log(`TEN_CHORD_BROWSER_PROBES_PASSED=${passed}`);
console.log("SIX_CHORD_ROUTE_REGRESSION=passed");
if (failures.length) {
  console.error(failures.join("\n"));
  process.exit(1);
}
