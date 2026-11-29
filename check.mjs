// The Zoo in headless Chrome. Run after `make bundle` (`make check`):
//
//   node check.mjs [port]
//
// Serves public/ itself on 127.0.0.1 (default port 4314: not the Zoo's
// registered :3014, which `bosun serve` may be holding), drives headless
// Chrome through puppeteer-core, and stops the server when done.
//
// For every creature, on its Zoo page and its Museum page, it steps every
// scrubbed plate through every frame, forward then back, and checks each
// frame; it checks the four panels, the Specimen and Sigil typesetting, and
// the animations brief §5.2 names (apo's reused tail is the same elements;
// hylo's split tree is never whole; futu emits several cells in one step;
// histo's memory fills). It fails on any console error, page error or
// missing resource, and saves screenshots to docs/screenshots/
// (SCREENSHOTS=no to skip).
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
let passes = 0;
const expect = (holds, words) => {
  if (holds) { passes++; console.log(`  pass  ${words}`); }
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
// back, checking the step counter and the marks at each frame. `atFrame`
// runs creature-specific checks with the figure at each frame, after the
// frame's transitions have had time to finish.
const scrubAll = async (label, atFrame) => {
  const figures = await page.$$(".page-current .plate-figure, .math-chapter .plate-figure");
  let scrubbed = 0;
  for (const figure of figures) {
    if (!(await figure.$(".scrubber"))) continue;
    scrubbed++;
    const counter = async () => figure.$eval(".scrubber-index", (el) => el.textContent);
    const total = Number((await counter()).match(/of (\d+)/)[1]);
    const seen = [];
    const memory = {};
    for (let step = 0; step <= total; step++) {
      await settle(560);
      const nodes = await figure.$$eval(".plate-node", (els) => els.length);
      const active = await figure.$$eval(".plate-node--active", (els) => els.length);
      seen.push({ step, nodes, active, text: await counter() });
      if (atFrame) await atFrame(figure, step, total, memory);
      if (step < total) await (await figure.$(".scrubber-forward")).click();
    }
    expect(seen.every((s, i) => s.text === `step ${i} of ${total}`), `${label}: scrubber counts 0..${total}`);
    expect(seen.every((s) => s.nodes > 0), `${label}: every frame draws its marks`);
    expect(seen[0].active === 0 && seen.slice(1).every((s) => s.active >= 1), `${label}: something is active at every step after the first frame`);
    for (let step = total; step > 0; step--) { await (await figure.$(".scrubber-back")).click(); await settle(30); }
    expect((await counter()) === `step 0 of ${total}`, `${label}: steps back to the start`);
  }
  return scrubbed;
};

// Creature-specific checks, run at every frame of the scrubbed plates.
const special = {
  // The reused tail is the same elements: the DOM nodes keyed in.r.0.0 and
  // in.r.0.0.0 (7 and 9) at the first frame are the very nodes at the last,
  // and they have moved.
  apo: async (figure, step, total) => {
    const keys = ["in.r.0.0", "in.r.0.0.0"];
    if (step === 0) {
      await figure.evaluate((el, tail) => {
        el.zooTail = tail.map((key) => el.querySelector(`.plate-node[data-key="${key}"]`));
        el.zooTailPlaces = el.zooTail.map((node) => node && node.getAttribute("cy"));
      }, keys);
    }
    if (step === total) {
      const same = await figure.evaluate((el, tail) =>
        tail.every((key, i) => el.zooTail[i] !== null && el.zooTail[i] === el.querySelector(`.plate-node[data-key="${key}"]`)), keys);
      const moved = await figure.evaluate((el) => el.zooTail.every((node, i) => node && node.getAttribute("cy") !== el.zooTailPlaces[i]));
      const reused = await figure.$$eval(".plate-node--reused", (els) => els.length);
      expect(same && moved && reused >= 2, `apo: the reused tail [7, 9] is the same elements, moved (same=${same}, moved=${moved}, reused=${reused})`);
    }
  },
  // The split tree is never all present: count its cells at every frame.
  hylo: async (figure, step, total, memory) => {
    const cells = await figure.$$eval(".plate-node:not(.plate-node--seed)", (els) => els.length);
    memory.most = Math.max(memory.most || 0, cells);
    if (step === total) expect(memory.most < 11, `hylo: at most ${memory.most} of the split tree's 11 nodes drawn at once`);
  },
  // Futu emits several cells in one step.
  futu: async (figure, step) => {
    if (step === 1) {
      const active = await figure.$$eval(".plate-node--active", (els) => els.length);
      expect(active >= 3, `futu: the first step emits ${active} cells at once`);
    }
  },
  // Histo's memory fills, one answer per step.
  histo: async (figure, step, total, memory) => {
    const answers = await figure.$$eval(".plate-caption-text", (els) => els.length);
    memory.grew = (memory.grew ?? true) && answers === step;
    if (step === total) expect(memory.grew && answers === 8, `histo: the memory gains one answer per step, 8 in the end (${answers})`);
  },
};

const creatures = ["cata", "ana", "para", "apo", "histo", "futu", "zygo", "gapo", "mutu", "hylo", "dyna"];

console.log("Cover");
await visit("#/");
await shoot("new-cover");

for (const creature of creatures) {
  console.log(`${creature}: Zoo page`);
  await visit(`#/zoo/${creature}`);
  const panels = await page.$$eval(".page-current .comic-strip .comic-panel", (els) =>
    els.map((el) => ({ speech: el.querySelector(".speech-bubble")?.textContent ?? "", nodes: el.querySelectorAll(".plate-node").length })));
  expect(panels.length === 4 && panels.every((p) => p.nodes > 0 && p.speech.length > 0),
    `${creature}: four panels, each drawn and spoken (${panels.map((p) => p.nodes)})`);
  expect(await page.$(".page-current .algebra-panel .specimen-doc.picture-book .row") !== null,
    `${creature}: the (co)algebra, full width below the strip, set by Specimen in the picture-book skin`);
  await settle(600);
  await shoot(`new-${creature}-zoo`);
  expect((await scrubAll(`${creature} zoo replay`, special[creature])) === 1, `${creature}: the Zoo page has one scrubbed plate`);

  console.log(`${creature}: Museum page`);
  await visit(`#/museum/${creature}`);
  expect(await page.$(".math-general .sigil-signature .sig-full") !== null, `${creature}: the signature is set by Sigil`);
  const steps = await page.$$eval(".math-step .sigil-signature .sig-full", (els) => els.length);
  expect(steps >= 5, `${creature}: ${steps} derivation steps, each set by Sigil`);
  expect((await page.$$(".sigil-unparsed")).length === 0, `${creature}: Sigil parsed every signature`);
  const codeRows = await page.$$eval(".math-section .specimen-doc .row", (els) => els.length);
  expect(codeRows >= 2, `${creature}: the code is set by Specimen (${codeRows} rows)`);
  await settle(600);
  await shoot(`new-${creature}-museum`);
  expect((await scrubAll(`${creature} museum plate`, special[creature])) === 1, `${creature}: the Museum page has one scrubbed plate`);
}

expect(errors.length === 0, `no console errors${errors.length ? ": " + errors.join(" / ") : ""}`);

await browser.close();
server.close();
console.log(failures === 0 ? `All ${passes} checks pass.` : `${failures} of ${passes + failures} checks failed.`);
process.exit(failures === 0 ? 0 : 1);
