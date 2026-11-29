// The Zoo in headless Chrome. Run after `make bundle` (`make check`):
//
//   node check.mjs [port]
//
// Serves public/ itself on 127.0.0.1 (default port 4314: not the Zoo's
// registered :3014, which `bosun serve` may be holding), drives headless
// Chrome through puppeteer-core, and stops the server when done.
//
// For every creature it visits the three views (Story, Watch, Anatomy) and
// checks the navigation on each (brief §11.2: which creature and which view
// is visible, and the cover, every creature and every view is one click
// away, without scrolling); on Watch it steps the plate through every
// frame, forward then back, and checks each frame; it checks the four
// panels, the Specimen and Sigil typesetting, the old routes' redirects, and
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

// Lettering must not collide: every caption and note, in SVG units, against
// every other caption and note, every disc, and every edge. Returns the
// clashes found in one figure, as words.
const clashesIn = (figure) => figure.evaluate((el) => {
  const svg = el.querySelector("svg.plate");
  if (!svg) return [];
  const inset = 1;
  const box = (node) => {
    const b = node.getBBox();
    return { x0: b.x + inset, y0: b.y + inset, x1: b.x + b.width - inset, y1: b.y + b.height - inset, text: node.textContent };
  };
  const letters = [...svg.querySelectorAll(".plate-caption-text, .plate-note")].filter((n) => n.textContent !== "").map(box);
  const discs = [...svg.querySelectorAll(".plate-node")].map((n) => {
    const cx = Number(n.getAttribute("cx")), cy = Number(n.getAttribute("cy")), r = Number(n.getAttribute("r"));
    return { x0: cx - r + inset, y0: cy - r + inset, x1: cx + r - inset, y1: cy + r - inset, text: "disc " + n.getAttribute("data-key") };
  });
  const edges = [...svg.querySelectorAll(".plate-edge")].map((n) => ({
    ax: Number(n.getAttribute("x1")), ay: Number(n.getAttribute("y1")), bx: Number(n.getAttribute("x2")), by: Number(n.getAttribute("y2")),
  }));
  const overlap = (a, b) => a.x0 < b.x1 && b.x0 < a.x1 && a.y0 < b.y1 && b.y0 < a.y1;
  // Liang-Barsky: does the segment enter the rectangle?
  const crosses = (e, r) => {
    let t0 = 0, t1 = 1;
    const dx = e.bx - e.ax, dy = e.by - e.ay;
    for (const [p, q] of [[-dx, e.ax - r.x0], [dx, r.x1 - e.ax], [-dy, e.ay - r.y0], [dy, r.y1 - e.ay]]) {
      if (p === 0) { if (q < 0) return false; continue; }
      const t = q / p;
      if (p < 0) { if (t > t1) return false; if (t > t0) t0 = t; }
      else { if (t < t0) return false; if (t < t1) t1 = t; }
    }
    return t0 < t1;
  };
  const found = [];
  letters.forEach((a, i) => {
    letters.slice(i + 1).forEach((b) => { if (overlap(a, b)) found.push(`"${a.text}" overlaps "${b.text}"`); });
    discs.forEach((d) => { if (overlap(a, d)) found.push(`"${a.text}" overlaps ${d.text}`); });
    edges.forEach((e) => { if (crosses(e, a)) found.push(`"${a.text}" is crossed by an edge`); });
  });
  return found;
});

// Every drawn mark says what it is: a disc with no lettering in it and no
// caption beneath it is a mark whose label was lost. Returns their keys.
const unlabelledIn = (figure) => figure.evaluate((el) => {
  const svg = el.querySelector("svg.plate");
  if (!svg) return [];
  const lettered = (selector) => new Set([...svg.querySelectorAll(selector)]
    .filter((n) => n.textContent.trim() !== "").map((n) => n.getAttribute("data-key")));
  const inDisc = lettered(".plate-label");
  const beneath = lettered(".plate-caption-text");
  return [...svg.querySelectorAll(".plate-node")].map((n) => n.getAttribute("data-key"))
    .filter((key) => !inDisc.has(key) && !beneath.has(key));
});

// Open Watch by a "watch" link, step every frame forward and back with the
// keyboard, and go back with the browser. At every frame: the control bar
// does not move, the stage's viewBox does not change, the counter counts,
// the marks are drawn and lettered and do not collide. `atFrame` runs
// creature-specific checks at each frame, after its transitions have had
// time to end.
const playAll = async (label, openerId, expectedRoute, atFrame, { expectActive = true, shot = null } = {}) => {
  const opener = await page.$(`#${openerId}`);
  if (!opener) { expect(false, `${label}: there is a link to watch it (#${openerId})`); return; }
  const base = page.url();
  await opener.click();
  await settle();
  const modal = await page.$(".playback");
  if (!modal) { expect(false, `${label}: Watch opens`); return; }
  expect(page.url().endsWith(expectedRoute), `${label}: the link opens Watch at its reel (${page.url().split("#")[1]})`);
  const counter = async () => modal.$eval(".playback-index", (el) => el.textContent);
  const controls = async () => modal.$eval(".playback-controls", (el) => { const r = el.getBoundingClientRect(); return [r.x, r.y, r.width, r.height].map(Math.round).join(","); });
  const viewBox = async () => modal.$eval(".playback-stage svg", (el) => el.getAttribute("viewBox"));
  const total = Number((await counter()).match(/of (\d+)/)[1]);
  const seen = [];
  const memory = {};
  for (let step = 0; step <= total; step++) {
    await settle(560);
    seen.push({
      step,
      nodes: await modal.$$eval(".plate-node", (els) => els.length),
      active: await modal.$$eval(".plate-node--active", (els) => els.length),
      text: await counter(),
      controls: await controls(),
      viewBox: await viewBox(),
      clashes: await clashesIn(modal),
      unlabelled: await unlabelledIn(modal),
    });
    if (atFrame) await atFrame(modal, step, total, memory);
    if (shot && step === Math.floor(total / 2) && SAVE) await page.screenshot({ path: join(shots, shot) });
    if (step < total) await page.keyboard.press("ArrowRight");
  }
  expect(seen.every((s, i) => s.text === `step ${i} of ${total}`), `${label}: → steps 0..${total}`);
  expect(page.url().endsWith(expectedRoute), `${label}: on Watch, → steps the reel and does not change creature`);
  expect(seen.every((s) => s.controls === seen[0].controls), `${label}: the control bar does not move between frames`);
  expect(seen.every((s) => s.viewBox === seen[0].viewBox), `${label}: the stage's viewBox is the same at every frame`);
  expect(seen.every((s) => s.nodes > 0), `${label}: every frame draws its marks`);
  if (expectActive) expect(seen[0].active === 0 && seen.slice(1).every((s) => s.active >= 1), `${label}: something is active at every step after the first frame`);
  const blank = seen.filter((s) => s.unlabelled.length > 0);
  expect(blank.length === 0,
    `${label}: every drawn mark shows its label or value at every frame` +
      (blank.length ? ` (step ${blank[0].step}: ${blank[0].unlabelled.join(", ")} drawn empty)` : ""));
  const clashing = seen.filter((s) => s.clashes.length > 0);
  expect(clashing.length === 0,
    `${label}: no caption or note collides with another, a disc or an edge, at any frame` +
      (clashing.length ? ` (step ${clashing[0].step}: ${clashing[0].clashes.slice(0, 3).join("; ")})` : ""));
  for (let step = total; step > 0; step--) { await page.keyboard.press("ArrowLeft"); await settle(30); }
  const backAtStart = (await counter()) === `step 0 of ${total}`;
  await page.keyboard.press("End");
  await settle(80);
  const atEnd = (await counter()) === `step ${total} of ${total}`;
  await page.keyboard.press("Home");
  await settle(80);
  expect(backAtStart && atEnd && (await counter()) === `step 0 of ${total}`, `${label}: ← steps back to the start; End and Home jump`);
  // Space plays, and plays on its own.
  await page.keyboard.press(" ");
  await settle(1100);
  const played = (await counter()) !== `step 0 of ${total}`;
  await page.keyboard.press(" ");
  expect(played, `${label}: space plays the reel`);
  // The browser's Back returns to the page the link was on.
  await page.goBack();
  await settle();
  expect((await page.$(".playback")) === null && page.url() === base, `${label}: browser Back returns to the page it was opened from`);
};

// Creature-specific checks, run at every frame of the scrubbed plates.
const special = {
  // The reused tail is the same elements: the DOM nodes keyed in.r.0.0 and
  // in.r.0.0.0 (7 and 9) at the first frame are the very nodes at the last,
  // and they have moved.
  apo: async (figure, step, total) => {
    // Until it is placed, the newcomer 5 is the seed, and the seed says so.
    if (step < total) {
      const seedLabels = await figure.$$eval(".plate-node--seed", (els) => els.map((n) =>
        n.ownerSVGElement.querySelector(`.plate-label[data-key="${n.getAttribute("data-key")}"]`)?.textContent));
      expect(seedLabels.length === 1 && seedLabels[0] === "5", `apo: at step ${step} the seed shows the newcomer, 5 (${seedLabels})`);
    }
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

// `node check.mjs 4314 zygo hylo` checks only those creatures.
// The creatures whose plate has not been chosen yet.
const withoutPlate = ["para", "gapo"];
const allCreatures = ["cata", "ana", "para", "apo", "histo", "futu", "zygo", "gapo", "mutu", "hylo", "dyna"];
const chosen = process.argv.slice(3);
const creatures = chosen.length ? allCreatures.filter((c) => chosen.includes(c)) : allCreatures;

// A fold that consumes ends as one live value; a fold with memory ends with
// every cell still holding its value.
const consuming = ["cata", "para", "zygo", "mutu", "hylo"];
const remembering = { histo: 8, dyna: 11 };
const finalValues = (creature) => async (figure, step, total) => {
  if (step !== total) return;
  const live = await figure.$$eval(".plate-node--valued:not(.plate-node--ghost)", (els) => els.length);
  const cells = await figure.$$eval(".plate-node:not(.plate-node--ghost)", (els) => els.length);
  if (consuming.includes(creature)) expect(live === 1, `${creature}: the fold ends as exactly one live value disc (${live})`);
  if (remembering[creature]) expect(live === remembering[creature] && cells === remembering[creature],
    `${creature}: the fold keeps its memory: all ${remembering[creature]} cells hold their values at the end (${live} of ${cells})`);
};
const atEveryFrame = (creature) => async (figure, step, total, memory) => {
  if (special[creature]) await special[creature](figure, step, total, memory);
  await finalValues(creature)(figure, step, total);
};

// The registry, from the compiled program: what the cover must draw.
const law = await import(join(here, "output", "Zoo.Law", "index.js"));
const nameOf = (value) => value.constructor.name;
const expectedEdges = law.coverEdges.map((edge) =>
  nameOf(edge) === "Specialises"
    ? `${nameOf(edge.value0.simpler)}-to-${nameOf(edge.value0.general)}`
    : `${nameOf(edge.value0.fold)}-dual-${nameOf(edge.value0.unfold)}`).sort();

console.log("Cover");
await visit("#/");
const drawnEdges = (await page.$$eval(".cover-edge", (els) => els.map((el) => el.getAttribute("data-edge")))).sort();
expect(JSON.stringify(drawnEdges) === JSON.stringify(expectedEdges),
  `the cover draws exactly the registry's ${expectedEdges.length} edges (${drawnEdges.length} drawn)`);
const coverNodes = await page.$$eval(".cover-node", (els) => els.map((el) => el.getAttribute("data-species")));
expect(coverNodes.length === 11, `the cover shows all eleven creatures (${coverNodes.join(", ")})`);
// Folds left of the axis, unfolds right, each fold level with its dual.
const centres = await page.$$eval(".cover-node circle", (els) =>
  Object.fromEntries(els.map((el) => [el.parentNode.getAttribute("data-species"), { x: Number(el.getAttribute("cx")), y: Number(el.getAttribute("cy")) }])));
const axis = (centres.Hylo.x + centres.Dyna.x) / 2;
const folds = ["Cata", "Para", "Zygo", "Histo", "Mutu"], unfolds = ["Ana", "Apo", "Gapo", "Futu"];
expect(folds.every((s) => centres[s].x < axis) && unfolds.every((s) => centres[s].x > axis),
  "the cover is a mirror: folds left of the axis, unfolds right of it");
const pairs = [["Cata", "Ana"], ["Para", "Apo"], ["Zygo", "Gapo"], ["Histo", "Futu"]];
expect(pairs.every(([f, u]) => Math.abs(centres[f].y - centres[u].y) < 0.5), "each fold is level with its dual");
// No edge passes through a disc it does not join (sampled along each path).
const throughDiscs = await page.$$eval(".cover-edge", (els, centresIn) => {
  const found = [];
  for (const el of els) {
    const [from, , to] = el.getAttribute("data-edge").split(/-(to|dual)-/);
    const length = el.getTotalLength();
    for (let i = 1; i < 40; i++) {
      const p = el.getPointAtLength((length * i) / 40);
      for (const [species, c] of Object.entries(centresIn)) {
        if (species === from || species === to) continue;
        if (Math.hypot(p.x - c.x, p.y - c.y) < 31) found.push(`${el.getAttribute("data-edge")} through ${species}`);
      }
    }
  }
  return [...new Set(found)];
}, centres);
expect(throughDiscs.length === 0, `no cover edge passes through a creature it does not join${throughDiscs.length ? " (" + throughDiscs.join("; ") + ")" : ""}`);
expect((await page.$(".reptile-house")) !== null, "the reptile house corner is there, labelled not yet open");
await shoot("new-cover");
{
  const link = await page.$(".cover-anatomy-room");
  const href = link ? await link.evaluate((el) => el.getAttribute("href")) : null;
  const box = link ? await link.boundingBox() : null;
  expect(href === "#/museum/anatomy" && box && box.width > 150 && box.height > 30,
    `the cover's way into the anatomy room is a prominent link (href=${href}, ${box ? Math.round(box.width) + "×" + Math.round(box.height) : "none"})`);
}
await (await page.$('.cover-node[data-species="Hylo"]')).click();
await settle();
expect(page.url().endsWith("#/hylo/story"), `tapping hylo on the cover opens its story (${page.url().split("#")[1]})`);

// The navigation, checked on one view: everything named in brief §11.2 is
// on screen without scrolling, and is a link that goes where it says.
const viewSlugs = ["story", "watch", "anatomy"];
const navigationOn = async (creature, view) => {
  const label = `${creature} ${view}`;
  const bar = await page.evaluate(() => {
    const inView = (el) => {
      if (!el) return false;
      const r = el.getBoundingClientRect();
      const style = getComputedStyle(el);
      return r.width > 0 && r.height > 0 && r.top >= 0 && r.bottom <= innerHeight && r.left >= 0 && r.right <= innerWidth && style.visibility !== "hidden";
    };
    const bar = document.querySelector(".top-bar");
    const title = bar?.querySelector(".top-bar-title");
    const dots = [...(bar?.querySelectorAll(".creature-dot") ?? [])];
    const current = bar?.querySelector(".creature-dot--current");
    const views = [...(bar?.querySelectorAll(".view-switch") ?? [])];
    const currentView = bar?.querySelector(".view-switch--current");
    return {
      scrolled: scrollY,
      title: inView(title) ? title.getAttribute("href") : null,
      dots: dots.filter(inView).map((d) => ({ species: d.dataset.species, href: d.getAttribute("href"), name: d.getAttribute("aria-label") })),
      current: current && inView(current.querySelector(".creature-dot-name")) ? { species: current.dataset.species, name: current.querySelector(".creature-dot-name").textContent, enlarged: current.querySelector(".creature-dot-disc").getBoundingClientRect().width > dots.find((d) => d !== current).querySelector(".creature-dot-disc").getBoundingClientRect().width } : null,
      views: views.filter(inView).map((v) => ({ words: v.textContent, href: v.getAttribute("href") })),
      currentView: currentView && inView(currentView) ? currentView.textContent : null,
    };
  });
  const viewWord = view[0].toUpperCase() + view.slice(1);
  expect(bar.scrolled === 0 && bar.title === "#/", `${label}: the title, linking to the cover, is on screen`);
  expect(bar.current && bar.current.species === creature && bar.current.name === creature && bar.current.enlarged,
    `${label}: the current creature's dot is enlarged and named (${JSON.stringify(bar.current)})`);
  expect(bar.currentView === viewWord, `${label}: the current view, ${viewWord}, is marked in the switch (${bar.currentView})`);
  const dotsRight = bar.dots.length === 11 && bar.dots.every((d, i) => d.species === allCreatures[i] && d.name === d.species && d.href === `#/${d.species}/${view}`);
  expect(dotsRight, `${label}: all eleven creatures, in book order, each one click away in this view (${bar.dots.length} on screen)`);
  const viewsRight = bar.views.length === 3 && bar.views.every((v, i) => v.words === ["Story", "Watch", "Anatomy"][i] && v.href === `#/${creature}/${viewSlugs[i]}`);
  expect(viewsRight, `${label}: the three views of ${creature}, each one click away (${bar.views.map((v) => v.href).join(" ")})`);
};

// Clicking moves along one axis and keeps the other.
const axesFrom = async (creature, view) => {
  const other = allCreatures[(allCreatures.indexOf(creature) + 5) % allCreatures.length];
  await (await page.$(`.creature-dot[data-species="${other}"]`)).click();
  await settle(400);
  const kept = page.url().endsWith(`#/${other}/${view}`);
  await page.goBack();
  await settle(400);
  const otherView = viewSlugs[(viewSlugs.indexOf(view) + 1) % 3];
  await (await page.$(`.view-switch--${otherView}`)).click();
  await settle(400);
  const keptCreature = page.url().endsWith(`#/${creature}/${otherView}`);
  await page.goBack();
  await settle(400);
  expect(kept && keptCreature, `${creature} ${view}: a dot changes creature and keeps the view; the switch changes view and keeps the creature`);
};

console.log("Old routes redirect");
for (const [old, now] of [
  ["#/zoo/cata", "#/cata/story"],
  ["#/museum/cata", "#/cata/anatomy"],
  ["#/zoo/hylo/play", "#/hylo/watch"],
  ["#/museum/hylo/play", "#/hylo/watch"],
  ["#/museum/para/play/para-becomes-zygo", "#/para/watch/para-becomes-zygo"],
  ["#/museum", "#/"],
]) {
  await visit(old);
  expect(page.url().endsWith(now), `${old} redirects to ${now} (${page.url().split("#")[1]})`);
}
await visit("#/museum/anatomy");
expect(page.url().endsWith("#/museum/anatomy") && (await page.$(".anatomy-room")) !== null, "#/museum/anatomy is still the anatomy room");

console.log("The anatomy room");
await visit("#/museum/anatomy");
const machines = await page.$$eval(".anatomy-machine .sigil-signature .sig-full", (els) => els.length);
expect(machines === 2, `the two machines, gcata and gana, set by Sigil (${machines})`);
const machineSize = await page.$eval(".anatomy-machine .sig-full", (el) => parseFloat(getComputedStyle(el).fontSize));
expect(machineSize >= 17, `the machines' signatures are set large (${machineSize}px)`);
const equations = await page.$$eval(".anatomy-equation .specimen-doc .row", (els) => els.length);
const defined = await page.$$eval(".anatomy-verdict--defined", (els) => els.length);
const proved = await page.$$eval(".anatomy-verdict--proved", (els) => els.length);
expect(equations === 8 && defined === 3 && proved === 5,
  `eight equations set by Specimen, three matryoshka's definitions and five tested theorems (${equations}, ${defined}, ${proved})`);
await shoot("new-anatomy-room");
{
  const dots = await page.$$eval(".top-bar .creature-dot", (els) => els.map((el) => el.getAttribute("href")));
  expect(dots.length === 11 && dots.every((href, i) => href === `#/${allCreatures[i]}/anatomy`), "the anatomy room's bar opens each creature's anatomy");
  await (await page.$(".top-bar-title")).click();
  await settle();
  const arrived = page.url().endsWith("#/") && (await page.$(".cover-title")) !== null;
  await page.goBack();
  await settle();
  expect(arrived && page.url().endsWith("#/museum/anatomy"), "the anatomy room's title links to the cover, and browser back returns");
}

console.log("Strict and lazy");
for (const creature of ["ana", "futu"]) {
  await visit(`#/${creature}/anatomy`);
  const sidebar = await page.$eval(".museum-sidebar", (el) => el.textContent).catch(() => "");
  expect(/Mu and Nu/.test(sidebar) && /\[0,1,2,3,4\]/.test(sidebar), `${creature}: the strict/lazy sidebar, with the infinite unfold observed as [0,1,2,3,4]`);
}

console.log("One law, animated");
for (const [creature, name] of [["para", "para-becomes-zygo"], ["apo", "apo-becomes-gapo"]]) {
  await visit(`#/${creature}/anatomy`);
  expect((await page.$(".museum-transformation .plate-figure")) !== null, `${creature}: the transformation ${name} is on the page, still`);
  const morph = async (modal, step, total, memory) => {
    const keys = await modal.$$eval(".plate-node", (els) => els.map((el) => el.getAttribute("data-key")));
    const captions = await modal.$$eval(".plate-caption-text", (els) => els.map((el) => el.textContent).sort());
    const where = ["start", "middle", "end"][step];
    if (SAVE && where) await modal.screenshot({ path: join(shots, `transformation-${name}-${where}.png`) });
    if (step === 0) {
      memory.keys = keys;
      memory.captions = captions;
      await modal.evaluate((el) => {
        el.zooStart = Object.fromEntries([...el.querySelectorAll(".plate-node")].map((n) => [n.getAttribute("data-key"), n]));
      });
    }
    if (step === 1) {
      const kept = await modal.evaluate((el) =>
        [...el.querySelectorAll(".plate-node")].filter((n) => el.zooStart[n.getAttribute("data-key")] === n).length);
      expect(kept > 0, `${name}: the morph keeps ${kept} marks as the same elements`);
    }
    if (step === total) {
      if (name === "apo-becomes-gapo") {
        expect(memory.keys.includes("in.r.0.0") && keys.includes("in.r.0.0") && keys.includes("out.r.0.0.0") && !memory.keys.includes("out.r.0.0.0"),
          "apo-becomes-gapo: the shared tail cell moves back to the input, and gapo's copy of it is a new cell");
      } else {
        expect(memory.captions.length > 0 && JSON.stringify(memory.captions) === JSON.stringify(captions),
          `para-becomes-zygo: para and zygo-with-embed print the same text at every node (${captions.join(" | ")})`);
      }
    }
  };
  await playAll(`${name} reel`, `watch-morph-${name}`, `#/${creature}/watch/${name}`, morph, { expectActive: false });
  await visit(`#/${creature}/watch`);
  const reels = await page.$$eval(".watch-reels .watch-reel", (els) => els.map((el) => el.getAttribute("href")));
  expect(JSON.stringify(reels) === JSON.stringify([`#/${creature}/watch`, `#/${creature}/watch/${name}`]),
    `${creature}: Watch lists its plate and, under it, the law's reel (${reels.join(" ")})`);
}

console.log("The dots name their creatures");
await visit("#/cata/story");
{
  const named = async (species) => page.$eval(`.creature-dot[data-species="${species}"] .creature-dot-name`, (el) => getComputedStyle(el).visibility);
  const before = await named("histo");
  await page.hover('.creature-dot[data-species="histo"]');
  await settle(200);
  const onHover = await named("histo");
  await page.mouse.move(5, 600);
  await page.focus('.creature-dot[data-species="futu"]');
  await settle(200);
  const onFocus = await named("futu");
  expect(before === "hidden" && onHover === "visible" && onFocus === "visible", `a dot names its creature on hover and on focus (${before}, ${onHover}, ${onFocus})`);
}

// The portrait on a Story page: whether it loaded, from where, its
// caption and credit, and how it is set.
const portraitHere = () => page.$eval(".chapter-header .creature-portrait", (el) => {
  const image = el.querySelector("img");
  return {
    loaded: Boolean(image?.complete && image.naturalWidth > 0),
    source: image?.getAttribute("src") ?? null,
    caption: el.querySelector("figcaption")?.textContent ?? "",
    blend: image ? getComputedStyle(image).mixBlendMode : null,
    plain: el.classList.contains("creature-portrait--hand-coloured"),
    mat: (() => {
      const frame = getComputedStyle(el.querySelector(".portrait-frame"));
      return { background: frame.backgroundColor, padding: frame.paddingTop };
    })(),
  };
}).catch(() => ({}));
const chosenArtist = () => page.$eval(".artist-switch-choice--current", (el) => el.textContent).catch(() => null);

console.log("The Story split");
// Where the two columns of a Story page are, and the portrait in the left.
const storyLayout = () => page.evaluate(() => {
  const box = (selector) => {
    const el = document.querySelector(selector);
    if (!el) return null;
    const r = el.getBoundingClientRect();
    return { left: r.left, right: r.right, top: r.top, bottom: r.bottom, width: r.width };
  };
  return {
    page: box(".story-split"),
    picture: box(".story-portrait-column"),
    frame: box(".story-portrait-column .portrait-frame"),
    title: box(".story-portrait-column .chapter-title"),
    explanation: box(".story-explanation"),
    overflow: document.documentElement.scrollWidth - innerWidth,
    height: innerHeight,
  };
});
await visit("#/cata/story");
{
  const at = await storyLayout();
  const share = at.picture.width / at.page.width;
  expect(at.picture.right <= at.explanation.left && Math.abs(at.picture.top - at.explanation.top) < 2 && share > 0.33 && share < 0.45,
    `desktop: the picture column sits left of the explanation, at ${Math.round(share * 100)}% of the page`);
  expect(at.frame.width >= 0.9 * at.picture.width, `desktop: the picture fills its column (${Math.round(at.frame.width)} of ${Math.round(at.picture.width)}px)`);
  // Scroll to the foot: the explanation moves up by the whole scroll, the
  // picture column stays put.
  const scrolledBy = await page.evaluate(() => { scrollTo(0, document.documentElement.scrollHeight); return scrollY; });
  await settle(300);
  const scrolled = await storyLayout();
  const explanationMoved = at.explanation.top - scrolled.explanation.top;
  expect(scrolledBy > 150 && Math.abs(explanationMoved - scrolledBy) < 2 && scrolled.picture.top >= 0 && scrolled.title.bottom <= scrolled.height,
    `desktop: after scrolling the explanation ${Math.round(scrolledBy)}px, the picture and title stay in view (picture top ${Math.round(scrolled.picture.top)}, title bottom ${Math.round(scrolled.title.bottom)})`);
}
await visit("#/para/story");
{
  const at = await storyLayout();
  expect(at.frame.width >= 0.9 * at.picture.width && (await page.$(".story-portrait-column .creature-portrait--to-come")) !== null,
    `desktop: para's placeholder holds the column in the same large frame (${Math.round(at.frame.width)} of ${Math.round(at.picture.width)}px)`);
}
await page.setViewport({ width: 420, height: 900 });
await visit("#/cata/story");
{
  const at = await storyLayout();
  expect(at.picture.bottom <= at.explanation.top && at.overflow <= 0,
    `narrow: the picture and title stack above the explanation, with no sideways scroll (overflow ${at.overflow}px)`);
  const bar = await page.$$eval(".top-bar .creature-dot, .top-bar .view-switch, .top-bar-title", (els) =>
    els.every((el) => { const r = el.getBoundingClientRect(); return r.left >= 0 && r.right <= innerWidth && r.top >= 0; }));
  expect(bar, "narrow: the whole top bar is on screen");
  if (SAVE) await page.screenshot({ path: join(shots, "new-cata-story-narrow.png") });
}
await page.setViewport({ width: 1280, height: 900 });

console.log("Illustrated by: Tenniel · Audubon");
await visit("#/cata/story");
expect((await page.$$(".chapter-header .artist-switch .artist-switch-choice")).length === 2 && (await chosenArtist()) === "Tenniel",
  `the switch is under the portrait, and Tenniel is the default (${await chosenArtist()})`);
expect((await page.$$(".top-bar .artist-switch")).length === 0, "the switch is not in the top bar");
await page.click(".artist-switch-choice--audubon");
await settle(500);
expect((await chosenArtist()) === "Audubon" && (await portraitHere()).source === "plates/audubon/web/cata.jpg", "choosing Audubon changes the portrait in place");
for (const creature of allCreatures) {
  await visit(`#/${creature}/story`);
  const portrait = await portraitHere();
  expect(portrait.loaded && portrait.source === `plates/audubon/web/${creature}.jpg`
      && /Illustration by John James Audubon, The Birds of America, public domain/.test(portrait.caption)
      && portrait.plain && portrait.blend === "normal" && (await chosenArtist()) === "Audubon",
    `${creature}: the choice holds across pages; its Audubon plate loads, plain (not washed), captioned and credited (${portrait.source}, ${portrait.blend})`);
  expect(portrait.mat && portrait.mat.background === "rgba(0, 0, 0, 0)" && portrait.mat.padding === "0px",
    `${creature}: no mat around the Audubon plate (background ${portrait.mat?.background}, padding ${portrait.mat?.padding})`);
  if (["cata", "apo", "histo"].includes(creature)) { await settle(300); await shoot(`new-${creature}-story-audubon`); }
}
await page.reload({ waitUntil: "networkidle0" });
await settle();
expect((await chosenArtist()) === "Audubon", "the choice survives a reload");
await visit("#/");
const reptile = async () => page.$eval(".reptile-house-plate", (el) => ({ source: el.getAttribute("src"), title: el.getAttribute("title"), loaded: el.complete && el.naturalWidth > 0 })).catch(() => ({}));
{
  const house = await reptile();
  expect(house.loaded && house.source === "plates/audubon/web/reptile-house.jpg" && /From The Zoology of the Voyage of H\.M\.S\. Beagle, public domain/.test(house.title),
    `the reptile house shows the Beagle's iguana, credited (${house.source})`);
  expect((await page.$eval(".cover-footer .artist-switch-choice--current", (el) => el.textContent).catch(() => null)) === "Audubon", "the cover's footer has the switch, showing the choice");
  await shoot("new-cover-audubon");
  await page.click(".cover-footer .artist-switch-choice--tenniel");
  await settle(500);
  const back = await reptile();
  expect(back.source === "plates/web/reptile-house.jpg", `choosing Tenniel on the cover brings back the Jabberwock (${back.source})`);
}
await visit("#/para/story");
expect((await chosenArtist()) === "Tenniel" && (await page.$(".chapter-header .creature-portrait--to-come")) !== null,
  "the choice made on the cover holds on the pages: Tenniel's para is still to come");

for (const creature of creatures) {
  const index = allCreatures.indexOf(creature);
  const previous = allCreatures[index - 1], next = allCreatures[index + 1];
  const footWords = `${previous ? "‹ " + previous : "‹ the cover"} · ${next ? next + " ›" : "the cover ›"}`;

  console.log(`${creature}: Story`);
  await visit(`#/${creature}/story`);
  await navigationOn(creature, "story");
  const panels = await page.$$eval(".page-frame .comic-strip .comic-panel", (els) =>
    els.map((el) => ({ speech: el.querySelector(".speech-bubble")?.textContent ?? "", nodes: el.querySelectorAll(".plate-node").length })));
  expect(panels.length === 4 && panels.every((p) => p.nodes > 0 && p.speech.length > 0),
    `${creature}: four panels, each drawn and spoken (${panels.map((p) => p.nodes)})`);
  if (consuming.includes(creature)) {
    const lastPanel = (await page.$$(".page-frame .comic-strip .comic-panel")).at(-1);
    const live = lastPanel ? await lastPanel.$$eval(".plate-node--valued:not(.plate-node--ghost)", (els) => els.length) : 0;
    expect(live === 1, `${creature}: the last panel shows the fold as one value (${live})`);
  }
  const panelBlanks = [];
  for (const panel of await page.$$(".page-frame .comic-strip .comic-panel")) panelBlanks.push(...(await unlabelledIn(panel)));
  expect(panelBlanks.length === 0,
    `${creature}: every mark in the four panels shows its label or value` + (panelBlanks.length ? ` (${panelBlanks.join(", ")} drawn empty)` : ""));
  const panelClashes = [];
  for (const panel of await page.$$(".page-frame .comic-strip .comic-panel")) panelClashes.push(...(await clashesIn(panel)));
  expect(panelClashes.length === 0,
    `${creature}: no lettering collides in the four panels` + (panelClashes.length ? ` (${panelClashes.slice(0, 3).join("; ")})` : ""));
  expect(await page.$(".page-frame .algebra-panel .specimen-doc.picture-book .row") !== null,
    `${creature}: the (co)algebra, full width below the strip, set by Specimen in the picture-book skin`);
  if (withoutPlate.includes(creature)) {
    expect(await page.$(".chapter-header .creature-portrait--to-come") !== null, `${creature}: the portrait slot stands beside the title, waiting for its picture`);
  } else {
    const portrait = await portraitHere();
    expect(portrait.loaded && portrait.source === `plates/web/${creature}.jpg` && /Illustration by John Tenniel, public domain/.test(portrait.caption) && portrait.blend === "multiply",
      `${creature}: its Tenniel portrait, web-sized, beside the title, washed, captioned and credited (${portrait.source}, ${portrait.blend})`);
  }
  expect((await page.$$(".page-frame .playback, .page-frame .playback-controls")).length === 0, `${creature}: nothing plays inline on Story`);
  {
    const again = await page.$eval(".story-explanation .watch-again", (el) => ({
      line: el.querySelector(".watch-again-line")?.textContent ?? "",
      drawings: el.querySelectorAll("svg, .plate-figure").length,
      href: el.querySelector(".watch-link")?.getAttribute("href"),
    })).catch(() => null);
    const plates = await page.$$eval(".story-explanation svg.plate", (els) => els.length);
    expect(again && again.line.length > 0 && again.drawings === 0 && again.href === `#/${creature}/watch` && plates === 4,
      `${creature}: the foot of Story is one line and a link to Watch, with no static drawing (${plates} plates on the page: the four panels)`);
  }
  expect((await page.$eval(".page-foot", (el) => el.textContent).catch(() => "")) === footWords, `${creature}: the foot of Story reads "${footWords}"`);
  await settle(600);
  await shoot(`new-${creature}-story`);
  await axesFrom(creature, "story");
  if (next) {
    await page.keyboard.press("ArrowRight");
    await settle(400);
    const moved = page.url().endsWith(`#/${next}/story`);
    await page.goBack();
    await settle(400);
    expect(moved, `${creature}: → on Story moves to ${next}'s story`);
  }

  console.log(`${creature}: Watch`);
  await visit(`#/${creature}/story`);
  await playAll(`${creature} reel`, `watch-${creature}`, `#/${creature}/watch`, atEveryFrame(creature), { shot: `new-${creature}-watch.png` });
  await visit(`#/${creature}/watch`);
  await navigationOn(creature, "watch");
  await axesFrom(creature, "watch");

  console.log(`${creature}: Anatomy`);
  await visit(`#/${creature}/anatomy`);
  await navigationOn(creature, "anatomy");
  expect(await page.$(".math-general .sigil-signature .sig-full") !== null, `${creature}: the signature is set by Sigil`);
  const steps = await page.$$eval(".math-step .sigil-signature .sig-full", (els) => els.length);
  expect(steps >= 5, `${creature}: ${steps} derivation steps, each set by Sigil`);
  expect((await page.$$(".sigil-unparsed")).length === 0, `${creature}: Sigil parsed every signature`);
  const codeRows = await page.$$eval(".math-section .specimen-doc .row", (els) => els.length);
  expect(codeRows >= 2, `${creature}: the code is set by Specimen (${codeRows} rows)`);
  expect((await page.$(".museum-sidenav")) === null, `${creature}: no right-hand creature list (the dots replace it)`);
  const watchHref = await page.$eval(`#watch-${creature}`, (el) => el.getAttribute("href")).catch(() => null);
  expect(watchHref === `#/${creature}/watch`, `${creature}: Anatomy links to Watch at the plate (${watchHref})`);
  expect((await page.$eval(".page-foot", (el) => el.textContent).catch(() => "")) === footWords, `${creature}: the foot of Anatomy reads "${footWords}"`);
  await settle(600);
  await shoot(`new-${creature}-anatomy`);
  await axesFrom(creature, "anatomy");
  if (previous) {
    await page.keyboard.press("ArrowLeft");
    await settle(400);
    const moved = page.url().endsWith(`#/${previous}/anatomy`);
    await page.goBack();
    await settle(400);
    expect(moved, `${creature}: ← on Anatomy moves to ${previous}'s anatomy`);
  }
}

expect(errors.length === 0, `no console errors${errors.length ? ": " + errors.join(" / ") : ""}`);

await browser.close();
server.close();
console.log(failures === 0 ? `All ${passes} checks pass.` : `${failures} of ${passes + failures} checks failed.`);
process.exit(failures === 0 ? 0 : 1);
