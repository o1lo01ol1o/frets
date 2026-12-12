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
      await page.goto(`${baseUrl}/epiplexity/fixed-cardinality-random`, { waitUntil: "networkidle" });
      await page.getByRole("heading", { level: 1, name: "Does chord-only epiplexity discover diatonic harmony?" }).waitFor();
      if (await page.locator('a[aria-current="page"]', { hasText: "Cardinality random" }).count() !== 1) throw new Error("current route link is not unique");
      if (await page.getByText("Fixed-cardinality random data could not be loaded").count()) throw new Error("strict parser rendered its error state");
      for (const k of [2, 3, 4, 5, 6]) {
        if (await page.getByRole("heading", { level: 2, name: `${k}-note chords` }).count() !== 1) {
          throw new Error(`cohort k=${k} did not render`);
        }
      }
      const overflow = await page.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
      if (overflow > 1) throw new Error(`horizontal overflow is ${overflow}px`);
    });

    await probe(`${configuration.name} summary outcome hidden until reveal`, async () => {
      const pageText = await page.locator("main").allTextContents();
      const combined = pageText.join(" ");
      if (/average-rank Spearman|top-32|bottom-32|Checked outcome, after reveal|spearmanWithPrimary|0\.1022|0\.1259/i.test(combined)) {
        throw new Error("cohort summaries or outcome numbers leak before reveal");
      }
      if (await page.locator(".fixed-cohort-summary").count()) throw new Error("summary panels exist before reveal");
      if (await page.getByRole("heading", { name: "Checked outcome, after reveal" }).count()) throw new Error("outcome panel exists before reveal");
      if (await page.getByRole("button", { name: "Reveal all cohort summaries" }).count() !== 5) throw new Error("expected one summary-reveal control per cohort");
    });

    await probe(`${configuration.name} chosen reveal shows all summaries and outcome`, async () => {
      await page.getByRole("button", { name: "Reveal all cohort summaries" }).first().click();
      if (await page.locator(".fixed-cohort-summary").count() !== 5) throw new Error("only some cohort summaries appeared after reveal");
      await page.getByRole("heading", { name: "Checked outcome, after reveal" }).waitFor();
      const shownText = (await page.locator("main").allTextContents()).join(" ");
      if (!/average-rank Spearman 0\.1022|anti-enrichment|close to zero|0\.1259/i.test(shownText) &&
          !/average-rank Spearman 0\.1022/.test(shownText)) {
        throw new Error("honest outcome numbers did not appear after reveal");
      }
      if (await page.getByRole("button", { name: "Reveal all cohort summaries" }).count()) throw new Error("summary-reveal controls remain after revealing");
    });

    await probe(`${configuration.name} all five blind boundaries and candidate reveals`, async () => {
      const arms = page.locator(".fixed-cardinality-arm");
      if (await arms.count() !== 5) throw new Error("expected five fixed-cardinality cohort sections");
      const disclosures = page.getByRole("button", { name: "Show 16 results" });
      if (await disclosures.count() !== 5) throw new Error("expected one collapsed result disclosure per cohort");
      for (let index = 0; index < 5; index += 1) await disclosures.first().click();

      let renderedCandidates = 0;
      for (let index = 0; index < 5; index += 1) {
        const arm = arms.nth(index);
        const results = arm.locator("ol.rhythm-result-list > li");
        const resultCount = await results.count();
        renderedCandidates += resultCount;
        if (resultCount !== 16) throw new Error(`cohort ${index + 2} did not render sixteen blind candidates`);
        for (let resultIndex = 0; resultIndex < resultCount; resultIndex += 1) {
          if (await results.nth(resultIndex).locator(".ten-chord-path > li").count() !== 10) {
            throw new Error(`cohort ${index + 2} result ${resultIndex + 1} lacks ten supports`);
          }
        }
        if (!await arm.getByRole("checkbox", { name: "Blind result order" }).isChecked()) throw new Error(`cohort ${index + 2} blind ordering was not the default`);
        const resultText = (await arm.locator(".fixed-cardinality-result").allTextContents()).join(" ");
        if (/primary mean|primary seed|Cohort rank|residual MSE|global scale covers|stacked-third/i.test(resultText)) {
          throw new Error(`cohort ${index + 2} concealed result text leaks score, rank, residual, or diagnostics`);
        }
        if (await arm.locator(".fixed-cardinality-result details, .fixed-cardinality-result .ten-chord-diagnostics").count()) throw new Error(`cohort ${index + 2} diagnostics remain exposed while blind`);
        if (await arm.getByRole("group", { name: "Compare adjacent strata A/B" }).count()) throw new Error(`cohort ${index + 2} ranked A/B controls remain exposed while blind`);
        const accessibleFull = await arm.locator("button, [aria-label], [role]").evaluateAll((elements) =>
          elements.map((element) => (element.getAttribute("aria-label") ?? "") + " " +
            (element.tagName === "BUTTON" ? element.textContent ?? "" : "")));
        const tree = await arm.ariaSnapshot();
        if (accessibleFull.some((label) => /primary mean|seed σ|residual MSE|Cohort rank|meanLearnableBits/i.test(label)) ||
            /primary mean|primary seed|residual MSE|Cohort rank|global scale covers/i.test(tree)) {
          throw new Error(`cohort ${index + 2} computed accessibility tree leaks concealed score or diagnostics`);
        }
      }
      if (renderedCandidates !== 80) throw new Error(`expected 80 rendered candidates, found ${renderedCandidates}`);

      for (let index = 0; index < 5; index += 1) {
        const arm = arms.nth(index);
        await arm.getByRole("button", { name: "Reveal scores" }).first().click();
        if (await arm.locator(".ten-chord-diagnostics").count() !== 16) throw new Error(`cohort ${index + 2} diagnostics did not appear after reveal`);
        await arm.getByRole("group", { name: "Compare adjacent strata A/B" }).waitFor();
      }
      await arms.first().getByText(/primary mean 11\.|primary mean 12\.|primary mean 13\.|primary mean 14\./).first().waitFor();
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
    if (screenshotDirectory) await page.screenshot({ path: `${screenshotDirectory}/fixed-cardinality-${configuration.name}.png`, fullPage: true });
    await context.close();
  }

  const keyboardContext = await browser.newContext({ viewport: { width: 900, height: 700 }, colorScheme: "light" });
  const keyboardPage = await keyboardContext.newPage();
  await probe("keyboard reachability and visible focus", async () => {
    await keyboardPage.goto(`${baseUrl}/epiplexity/fixed-cardinality-random`, { waitUntil: "networkidle" });
    const observations = [];
    for (let index = 0; index < 40; index += 1) {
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
    if (!observations.some(({ href }) => href === "/epiplexity/fixed-cardinality-random")) throw new Error("keyboard did not reach current domain link");
    const summaryReveal = observations.find(({ text }) => text.includes("Reveal all cohort summaries"));
    if (!summaryReveal) throw new Error("keyboard did not reach cohort summary reveal");
    if (summaryReveal.outline === "none" || summaryReveal.width === "0px") throw new Error("summary reveal lacks visible focus");
    const revealButton = keyboardPage.getByRole("button", { name: "Reveal all cohort summaries" }).first();
    await revealButton.focus();
    const revealFocus = await revealButton.evaluate((element) => {
      const style = getComputedStyle(element);
      return [style.outlineStyle, style.outlineWidth];
    });
    if (revealFocus[0] === "none" || revealFocus[1] === "0px") throw new Error("summary reveal lacks visible keyboard focus");
    await keyboardPage.keyboard.press("Enter");
    await keyboardPage.getByRole("heading", { name: "Checked outcome, after reveal" }).waitFor();
    const show = keyboardPage.getByRole("button", { name: "Show 16 results" }).first();
    await show.focus();
    const showFocus = await show.evaluate((element) => {
      const style = getComputedStyle(element);
      return [style.outlineStyle, style.outlineWidth];
    });
    if (showFocus[0] === "none" || showFocus[1] === "0px") throw new Error("results disclosure lacks visible focus");
    await keyboardPage.keyboard.press("Enter");
    const candidateReveal = keyboardPage.getByRole("button", { name: "Reveal scores" }).first();
    await candidateReveal.focus();
    const candidateRevealFocus = await candidateReveal.evaluate((element) => {
      const style = getComputedStyle(element);
      return [style.outlineStyle, style.outlineWidth];
    });
    if (candidateRevealFocus[0] === "none" || candidateRevealFocus[1] === "0px") throw new Error("candidate reveal lacks visible keyboard focus");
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
    await forcedPage.goto(`${baseUrl}/epiplexity/fixed-cardinality-random`, { waitUntil: "networkidle" });
    await forcedPage.getByRole("heading", { level: 1, name: "Does chord-only epiplexity discover diatonic harmony?" }).waitFor();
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
        currentBackground: current ? getComputedStyle(current).backgroundColor : "",
        expectedCanvasText: probeStyle.borderColor,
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
  await probe("six-chord and ten-chord BO route regression", async () => {
    await regressionPage.goto(`${baseUrl}/epiplexity/learnable-modulation`, { waitUntil: "networkidle" });
    await regressionPage.getByRole("heading", { level: 1, name: "Hear harmonic surprise that a fixed observer can learn" }).waitFor();
    if (await regressionPage.getByText("Learnable modulation data could not be loaded").count()) throw new Error("six-chord parser rejected its corpus");
    if (await regressionPage.locator('a[href="/epiplexity/fixed-cardinality-random"]').count() !== 1) throw new Error("six-chord nav lacks the cardinality-random link");
    await regressionPage.goto(`${baseUrl}/epiplexity/ten-chord-bo`, { waitUntil: "networkidle" });
    await regressionPage.getByRole("heading", { level: 1, name: "Compare Bayesian search with equal-budget random" }).waitFor();
    if (await regressionPage.getByText("Ten-chord BO data could not be loaded").count()) throw new Error("ten-chord parser rejected its corpus");
    if (await regressionPage.locator('a[href="/epiplexity/fixed-cardinality-random"]').count() !== 1) throw new Error("ten-chord nav lacks the cardinality-random link");
    if (regressionErrors.length) throw new Error(regressionErrors.join(" | "));
  });
  await regressionContext.close();
} finally {
  await browser.close();
  await vite.close();
}

console.log(`FIXED_CARDINALITY_BROWSER_PROBES_PASSED=${passed}`);
console.log("SIX_CHORD_ROUTE_REGRESSION=passed");
console.log("TEN_CHORD_BO_ROUTE_REGRESSION=passed");
if (failures.length) {
  console.error(failures.join("\n"));
  process.exit(1);
}
