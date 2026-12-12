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
if (!address || typeof address === "string") throw new Error("Vite did not expose a local verification port");
const baseUrl = `http://127.0.0.1:${address.port}`;
const browser = await chromium.launch({ headless: true });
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
    page.on("console", (message) => {
      if (message.type() === "error") runtimeErrors.push(message.text());
    });
    page.on("pageerror", (error) => runtimeErrors.push(error.message));
    page.on("response", (response) => {
      if (response.status() >= 400) runtimeErrors.push(`${response.status()} ${response.url()}`);
    });

    await probe(`${configuration.name} route and responsive layout`, async () => {
      await page.goto(`${baseUrl}/epiplexity/learnable-modulation`, { waitUntil: "networkidle" });
      await page.getByRole("heading", { level: 1, name: "Hear harmonic surprise that a fixed observer can learn" }).waitFor();
      if (await page.locator('a[aria-current="page"]', { hasText: "Learnable novelty" }).count() !== 1) {
        throw new Error("current listening-domain link is not unique");
      }
      if (await page.getByText("Learnable modulation data could not be loaded").count()) {
        throw new Error("the checked parser rendered its error state");
      }
      const overflow = await page.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
      if (overflow > 1) throw new Error(`horizontal overflow is ${overflow}px`);
    });

    await probe(`${configuration.name} blind disclosure`, async () => {
      await page.getByRole("button", { name: "Show 16 results" }).click();
      if (await page.locator("ol.rhythm-result-list > li").count() !== 16) throw new Error("sixteen strata did not render");
      await page.getByRole("checkbox", { name: "Blind result order" }).check();
      await page.getByText("Scores and empirical positions are hidden. Listen before revealing them.").waitFor();
      if (await page.locator(".learnable-result details").count() !== 0) throw new Error("diagnostic details remain exposed while concealed");
      if (await page.getByRole("group", { name: "Compare adjacent strata A/B" }).count() !== 0) throw new Error("ranked A/B controls remain exposed while concealed");
      if (await page.locator('section[aria-label^="Blind learnable modulation candidate"]').count() !== 16) throw new Error("blind accessible names leak ranked ordinals");
      await page.getByRole("button", { name: "Reveal scores" }).click();
      if (await page.locator(".learnable-result details").count() !== 16) throw new Error("diagnostics did not return after reveal");
      await page.getByRole("group", { name: "Compare adjacent strata A/B" }).waitFor();
    });

    await probe(`${configuration.name} playback feedback`, async () => {
      await page.getByRole("button", { name: "Play six-chord candidate" }).first().click();
      await page.getByRole("button", { name: "Stop" }).first().waitFor({ timeout: 10000 });
      const status = (await page.getByRole("status").first().textContent()) ?? "";
      if (!/Playing|Opening/.test(status)) throw new Error(`playback did not expose progress: ${status}`);
      await page.getByRole("button", { name: "Stop" }).first().click();
      await page.getByText("6 quarter-note chords").first().waitFor();
    });

    await probe(`${configuration.name} WCAG mechanical audit`, async () => {
      await page.addScriptTag({ path: axePath });
      const audit = await page.evaluate(async () => globalThis.axe.run(document, {
        runOnly: { type: "tag", values: ["wcag2a", "wcag2aa", "wcag21aa", "wcag22aa"] },
      }));
      const serious = audit.violations.filter((violation) => ["serious", "critical"].includes(violation.impact ?? ""));
      if (serious.length) throw new Error(serious.map((violation) => `${violation.id}:${violation.nodes.length}`).join(","));
      if (runtimeErrors.length) throw new Error(runtimeErrors.join(" | "));
    });

    const screenshotDirectory = process.env.BROWSER_SCREENSHOT_DIR;
    if (screenshotDirectory) await page.screenshot({ path: `${screenshotDirectory}/learnable-${configuration.name}.png`, fullPage: true });
    await context.close();
  }

  const keyboardContext = await browser.newContext({ viewport: { width: 900, height: 700 }, colorScheme: "light" });
  const keyboardPage = await keyboardContext.newPage();
  await probe("keyboard reachability and visible focus", async () => {
    await keyboardPage.goto(`${baseUrl}/epiplexity/learnable-modulation`, { waitUntil: "networkidle" });
    const observations = [];
    for (let index = 0; index < 30; index += 1) {
      await keyboardPage.keyboard.press("Tab");
      observations.push(await keyboardPage.evaluate(() => {
        const active = document.activeElement;
        const style = active ? getComputedStyle(active) : null;
        return { text: active?.textContent?.trim() ?? "", id: active?.id ?? "", outline: style?.outlineStyle ?? "none", width: style?.outlineWidth ?? "0px" };
      }));
    }
    for (const expected of ["Play highest learned-ε candidate", "Show 16 results"]) {
      if (!observations.some(({ text }) => text.includes(expected))) throw new Error(`keyboard did not reach ${expected}`);
    }
    if (!observations.some(({ id }) => id === "learnable-bpm")) throw new Error("keyboard did not reach tempo input");
    const play = observations.find(({ text }) => text.includes("Play highest learned-ε candidate"));
    if (!play || play.outline === "none" || play.width === "0px") throw new Error("primary playback lacks visible focus");
  });
  await keyboardContext.close();

  const forcedContext = await browser.newContext({
    viewport: { width: 800, height: 700 },
    forcedColors: "active",
    reducedMotion: "reduce",
  });
  const forcedPage = await forcedContext.newPage();
  await probe("forced colors and reduced motion", async () => {
    await forcedPage.goto(`${baseUrl}/epiplexity/learnable-modulation`, { waitUntil: "networkidle" });
    await forcedPage.getByRole("heading", { level: 1, name: "Hear harmonic surprise that a fixed observer can learn" }).waitFor();
    await forcedPage.getByRole("button", { name: "Show 16 results" }).click();
    const overflow = await forcedPage.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
    if (overflow > 1) throw new Error(`forced-colors horizontal overflow is ${overflow}px`);
  });
  await forcedContext.close();
} finally {
  await browser.close();
  await vite.close();
}

console.log(`LEARNABLE_BROWSER_PROBES_PASSED=${passed}`);
if (failures.length) {
  console.error(failures.join("\n"));
  process.exit(1);
}
