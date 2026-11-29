// Old and new, side by side, for the look check (brief §8.9).
//
//   node tools/side-by-side.mjs
//
// For each page in `pairs`, composes docs/screenshots/old-<page>.png and
// new-<page>.png into side-by-side-<page>.png, by rendering a two-column
// page in headless Chrome. Run after `make check` has taken the new ones.
// PUPPETEER_FROM and CHROME as for check.mjs.
import { createRequire } from "node:module";
import { readFileSync, existsSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const shots = join(here, "..", "docs", "screenshots");
const CHROME = process.env.CHROME || "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const require = createRequire(join(process.env.PUPPETEER_FROM || process.env.HOME, "node_modules/"));
const puppeteer = require("puppeteer-core");

const pairs = ["cover", "cata-zoo", "cata-museum", "hylo-zoo"];

const browser = await puppeteer.launch({ executablePath: CHROME, headless: "new" });
const page = await browser.newPage();
await page.setViewport({ width: 2600, height: 1000 });
for (const name of pairs) {
  const old = join(shots, `old-${name}.png`);
  const now = join(shots, `new-${name}.png`);
  if (!existsSync(old) || !existsSync(now)) { console.log(`skip ${name}: a screenshot is missing`); continue; }
  const image = (path) => `data:image/png;base64,${readFileSync(path).toString("base64")}`;
  await page.setContent(`<!doctype html><html><body style="margin:0;background:#fff;font:16px sans-serif">
    <div style="display:flex;gap:20px;align-items:flex-start;padding:20px">
      <figure style="margin:0;width:1280px"><figcaption style="padding:6px 0">old: ${name}</figcaption><img style="width:1280px" src="${image(old)}"></figure>
      <figure style="margin:0;width:1280px"><figcaption style="padding:6px 0">new: ${name}</figcaption><img style="width:1280px" src="${image(now)}"></figure>
    </div></body></html>`, { waitUntil: "load" });
  await page.screenshot({ path: join(shots, `side-by-side-${name}.png`), fullPage: true });
  console.log(`side-by-side-${name}.png`);
}
await browser.close();
