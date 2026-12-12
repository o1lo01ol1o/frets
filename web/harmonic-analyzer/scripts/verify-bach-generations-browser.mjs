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
const browser = await chromium.launch({ headless: true, executablePath: findInstalledChromium() ?? undefined });
const failures = [];
let passed = 0;
const probe = async (name, action) => {
  try { await action(); passed += 1; }
  catch (error) { failures.push(`${name}: ${error instanceof Error ? error.message : String(error)}`); }
};

try {
  for (const configuration of [
    { name: "desktop-light", viewport: { width: 1440, height: 1000 }, colorScheme: "light" },
    { name: "mobile-dark", viewport: { width: 390, height: 844 }, colorScheme: "dark" },
  ]) {
    const context = await browser.newContext({ viewport: configuration.viewport, colorScheme: configuration.colorScheme, reducedMotion: "reduce" });
    const page = await context.newPage();
    const runtimeErrors = [];
    page.on("console", (message) => { if (message.type() === "error") runtimeErrors.push(message.text()); });
    page.on("pageerror", (error) => runtimeErrors.push(error.message));
    page.on("response", (response) => { if (response.status() >= 400) runtimeErrors.push(`${response.status()} ${response.url()}`); });

    await probe(`${configuration.name} route and responsive publication`, async () => {
      await page.goto(`${baseUrl}/epiplexity/bach-generations`, { waitUntil: "networkidle" });
      await page.getByRole("heading", { level: 1, name: "Listen across every published Bach continuation search" }).waitFor();
      if (await page.getByText("Recent Bach generations could not be loaded").count()) throw new Error("strict parser rendered its error state");
      if (await page.locator('a[aria-current="page"]', { hasText: "Recent Bach generations" }).count() !== 1) throw new Error("current route link is not unique");
      if (await page.getByRole("heading", { level: 2, name: "Prefix-conditioned scalar pilot" }).count() !== 1) throw new Error("conditioned publication missing");
      if (await page.getByRole("heading", { level: 2, name: "Music21-Bach three-axis frontier" }).count() !== 1) throw new Error("three-axis publication missing");
      const overflow = await page.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
      if (overflow > 1) throw new Error(`horizontal overflow is ${overflow}px`);
    });

    await probe(`${configuration.name} all 16 candidates begin blind`, async () => {
      await page.getByRole("button", { name: "Show 4 results" }).click();
      await page.getByRole("button", { name: "Show 12 results" }).click();
      const results = page.locator(".bach-recent-result");
      if (await results.count() !== 16) throw new Error(`expected 16 candidates, found ${await results.count()}`);
      if (await page.getByRole("checkbox", { name: "Blind result order" }).count() !== 2) throw new Error("missing blind controls");
      for (const checkbox of await page.getByRole("checkbox", { name: "Blind result order" }).all()) {
        if (!await checkbox.isChecked()) throw new Error("blind ordering was not the default");
      }
      const text = (await results.allTextContents()).join(" ");
      if (/validation bits|validation transfer|reporting bits|reporting transfer|reporting-nondominated|reporting-dominated|tri50-island|bach-window-50-island|generic \d|Bach-trained \d/i.test(text)) {
        throw new Error("concealed candidate text leaks identity, axes, or reporting frontier status");
      }
      if (await results.locator("details, .bach-cem-piano-roll, .bach-recent-score-grid").count()) throw new Error("concealed diagnostics or notation remain in the DOM");
      const candidateTrees = [];
      for (const candidate of await results.all()) candidateTrees.push(await candidate.ariaSnapshot());
      if (/tri50-island|bach-window-50-island|validation bits|reporting-nondominated|reporting-dominated/i.test(candidateTrees.join(" "))) throw new Error("accessibility tree leaks concealed candidate data");
    });

    await probe(`${configuration.name} explicit reveal exposes complete diagnostics`, async () => {
      const reveals = page.getByRole("button", { name: "Reveal scores" });
      while (await reveals.count()) await reveals.first().click();
      if (await page.locator(".bach-cem-piano-roll").count() !== 16) throw new Error("not all piano rolls appeared");
      if (await page.locator(".bach-recent-result details").count() !== 16) throw new Error("not all diagnostics appeared");
      if (await page.getByText("reporting-nondominated", { exact: true }).count() !== 7) throw new Error("expected seven reporting-nondominated labels");
      if (await page.getByText("reporting-dominated", { exact: true }).count() !== 5) throw new Error("expected five reporting-dominated labels");
      if (await page.getByText(/validation bits/).count() !== 4) throw new Error("conditioned diagnostics missing");
      if (await page.getByText(/^generic \d/).count() !== 12) throw new Error("three-axis diagnostics missing");
    });

    await probe(`${configuration.name} blind and revealed playback report state`, async () => {
      const firstPlay = page.getByRole("button", { name: "Play complete source and continuation" }).first();
      await firstPlay.click();
      await page.waitForFunction(() => /Opening|Playing/.test(document.querySelector('[role="status"]')?.textContent ?? ""), null, { timeout: 10000 });
      const stop = page.getByRole("button", { name: "Stop" }).first();
      await stop.click();
      await page.waitForFunction(() => document.querySelector('[role="status"]')?.textContent?.includes("Ready"), null, { timeout: 10000 });
    });

    await probe(`${configuration.name} accessibility, console, and HTTP`, async () => {
      await page.addScriptTag({ path: axePath });
      const audit = await page.evaluate(async () => globalThis.axe.run(document, {
        runOnly: { type: "tag", values: ["wcag2a", "wcag2aa", "wcag21aa", "wcag22aa"] },
      }));
      const serious = audit.violations.filter((violation) => ["serious", "critical"].includes(violation.impact ?? ""));
      if (serious.length) throw new Error(serious.map((violation) => `${violation.id}:${violation.nodes.map((node) => `${node.target.join(" ")} ${node.failureSummary ?? ""}`).join(" | ")}`).join(","));
      if (runtimeErrors.length) throw new Error(runtimeErrors.join(" | "));
    });

    const screenshotDirectory = process.env.BROWSER_SCREENSHOT_DIR;
    if (screenshotDirectory) await page.screenshot({ path: `${screenshotDirectory}/bach-generations-${configuration.name}.png`, fullPage: true });
    await context.close();
  }

  const keyboardContext = await browser.newContext({ viewport: { width: 900, height: 760 }, colorScheme: "light" });
  const keyboardPage = await keyboardContext.newPage();
  await probe("keyboard reveal and playback controls have visible focus", async () => {
    await keyboardPage.goto(`${baseUrl}/epiplexity/bach-generations`, { waitUntil: "networkidle" });
    const show = keyboardPage.getByRole("button", { name: "Show 4 results" });
    await show.focus();
    let focus = await show.evaluate((element) => [getComputedStyle(element).outlineStyle, getComputedStyle(element).outlineWidth]);
    if (focus[0] === "none" || focus[1] === "0px") throw new Error("results disclosure lacks visible focus");
    await keyboardPage.keyboard.press("Enter");
    const reveal = keyboardPage.getByRole("button", { name: "Reveal scores" });
    await reveal.focus();
    focus = await reveal.evaluate((element) => [getComputedStyle(element).outlineStyle, getComputedStyle(element).outlineWidth]);
    if (focus[0] === "none" || focus[1] === "0px") throw new Error("reveal control lacks visible focus");
    await keyboardPage.keyboard.press("Enter");
    const play = keyboardPage.getByRole("button", { name: "Play complete source and continuation" }).first();
    await play.focus();
    focus = await play.evaluate((element) => [getComputedStyle(element).outlineStyle, getComputedStyle(element).outlineWidth]);
    if (focus[0] === "none" || focus[1] === "0px") throw new Error("play control lacks visible focus");
  });
  await keyboardContext.close();

  if (failures.length) throw new Error(`${failures.join("\n")}\n${passed} probes passed before failure`);
  console.log(`Bach recent-generations browser: ${passed} probes passed`);
} finally {
  await browser.close();
  await vite.close();
}
