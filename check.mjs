// The Zoo in headless Chrome. Run after `make bundle` (`make check`):
//
//   node check.mjs [port]
//
// Serves public/ itself on 127.0.0.1 (default port 4314: not the Zoo's
// registered :3014, which `bosun serve` may be holding),
// drives headless Chrome through puppeteer-core, and stops the server when
// done. For every page with plates it steps every scrubbed plate through
// every frame, forward then back, and fails on any console error or page
// error. It also checks that every still panel drew its marks, and saves
// screenshots to docs/screenshots/ (SCREENSHOTS=no to skip).
//
// CHROME: the browser's executable, if not at the macOS default.
// PUPPETEER_FROM: a directory whose node_modules holds puppeteer-core
// (default: $HOME).
import { createServer } from "node:http";
import { createRequire } from "node:module";
import { existsSync, mkdirSync, readFileSync } from "node:fs";
import { dirname, extname, join, normalize } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const port = Number(process.argv[2] || 4314);
const SAVE = process.env.SCREENSHOTS !== "no";
const CHROME = process.env.CHROME || "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const require = createRequire(join(process.env.PUPPETEER_FROM || process.env.HOME, "node_modules/"));
const puppeteer = require("puppeteer-core");
const publicDirectory = join(here, "public");
const shots = join(here, "docs", "screenshots");

if (!existsSync(join(publicDirectory, "bundle.js"))) {
  console.error("public/bundle.js is missing: run `make bundle` first");
  process.exit(2);
}
if (SAVE) mkdirSync(shots, { recursive: true });

let failures = 0;
const expect = (holds, words) => {
  if (holds) console.log(`  pass  ${words}`);
  else { failures++; console.log(`  FAIL  ${words}`); }
};

const types = { ".html": "text/html", ".js": "text/javascript", ".css": "text/css", ".png": "image/png" };
const server = createServer((request, response) => {
  let path = normalize(join(publicDirectory, decodeURIComponent(request.url.split("?")[0])));
  if (!path.startsWith(publicDirectory)) { response.writeHead(403); response.end(); return; }
  if (path.endsWith("/")) path = join(path, "index.html");
  if (!existsSync(path)) { response.writeHead(404); response.end(); return; }
  response.writeHead(200, { "content-type": types[extname(path)] || "application/octet-stream" });
  response.end(readFileSync(path));
});
await new Promise((resolve) => server.listen(port, "127.0.0.1", resolve));

const browser = await puppeteer.launch({ executablePath: CHROME, headless: "new" });
const page = await browser.newPage();
await page.setViewport({ width: 1280, height: 900 });
const errors = [];
// A missing resource is reported by URL (from the response), not by the
// console's URL-less "Failed to load resource"; the browser's own favicon
// request is not the page's.
page.on("console", (message) => {
  if (message.type() === "error" && !message.text().startsWith("Failed to load resource")) errors.push(message.text());
});
page.on("response", (response) => {
  if (response.status() >= 400 && !response.url().endsWith("/favicon.ico")) errors.push(`${response.status()} ${response.url()}`);
});
page.on("pageerror", (error) => errors.push(String(error)));
page.on("requestfailed", (request) => errors.push(`request failed: ${request.url()}`));

const settle = (ms = 700) => new Promise((resolve) => setTimeout(resolve, ms));
const visit = async (hash) => {
  await page.goto(`http://127.0.0.1:${port}/${hash}`, { waitUntil: "networkidle0" });
  await settle();
};
const shoot = async (name) => { if (SAVE) await page.screenshot({ path: join(shots, `${name}.png`), fullPage: true }); };

// Step every scrubbed plate on the page through every frame, forward and
// back, checking the step counter and the marks at each frame.
const scrubAll = async (label) => {
  const figures = await page.$$(".page-current .plate-figure, .math-chapter .plate-figure");
  let scrubbed = 0;
  for (const figure of figures) {
    if (!(await figure.$(".scrubber"))) continue;
    scrubbed++;
    const counter = async () => figure.$eval(".scrubber-index", (el) => el.textContent);
    const total = Number((await counter()).match(/of (\d+)/)[1]);
    const seen = [];
    for (let step = 0; step <= total; step++) {
      const nodes = await figure.$$eval(".plate-node", (els) => els.length);
      const active = await figure.$$eval(".plate-node--active", (els) => els.length);
      seen.push({ step, nodes, active, text: await counter() });
      if (step < total) { await (await figure.$(".scrubber-forward")).click(); await settle(80); }
    }
    expect(seen.every((s, i) => s.text === `step ${i} of ${total}`), `${label}: scrubber counts 0..${total}`);
    expect(seen.every((s) => s.nodes > 0), `${label}: every frame draws its marks`);
    expect(seen.slice(1).every((s) => s.active === 1) && seen[0].active === 0,
      `${label}: one node active per step after the first frame`);
    for (let step = total; step > 0; step--) { await (await figure.$(".scrubber-back")).click(); await settle(40); }
    expect((await counter()) === `step 0 of ${total}`, `${label}: steps back to the start`);
  }
  return scrubbed;
};

console.log("Cover");
await visit("#/");
await shoot("new-cover");

console.log("Cata, Zoo page");
await visit("#/zoo/cata");
const panels = await page.$$eval(".page-current .comic-strip .comic-panel", (els) =>
  els.map((el) => ({ speech: el.querySelector(".speech-bubble")?.textContent, nodes: el.querySelectorAll(".plate-node").length })));
expect(panels.length === 4 && panels.every((p) => p.nodes === 7), `four panels, each drawing the 7-node tree (${panels.map((p) => p.nodes)})`);
expect(panels.some((p) => /14/.test(p.speech)), "a bubble carries the result, from the trace");
expect(await page.$(".page-current .specimen-doc.picture-book .row") !== null, "the algebra is set by Specimen in the picture-book skin");
await shoot("new-cata-zoo");
expect((await scrubAll("cata zoo flip-book")) === 1, "the Zoo page has one scrubbed plate");

console.log("Cata, Museum page");
await visit("#/museum/cata");
expect(await page.$(".math-general .sigil-signature .sig-full") !== null, "the signature is set by Sigil");
const steps = await page.$$eval(".math-step .sigil-signature .sig-full", (els) => els.length);
expect(steps === 6, `six derivation steps, each set by Sigil (${steps})`);
expect((await page.$$(".sigil-unparsed")).length === 0, "Sigil parsed every signature");
const codeRows = await page.$$eval(".math-section .specimen-doc .row", (els) => els.length);
expect(codeRows >= 3, `the code is set by Specimen (${codeRows} rows)`);
const changes = await page.$$eval(".step-change", (els) => els.map((el) => el.textContent));
expect(changes.some((c) => /f\s*↦\s*ExpressionF/.test(c)), `the substitution f ↦ ExpressionF is read off the signatures (${changes.join(" | ")})`);
await shoot("new-cata-museum");
expect((await scrubAll("cata museum plate")) === 1, "the Museum page has one scrubbed plate");

expect(errors.length === 0, `no console errors${errors.length ? ": " + errors.join(" / ") : ""}`);

await browser.close();
server.close();
console.log(failures === 0 ? "All checks pass." : `${failures} check(s) failed.`);
process.exit(failures === 0 ? 0 : 1);
