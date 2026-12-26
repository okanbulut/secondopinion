// Opens the exported site in Chrome, waits for the results and saves them.
import { chromium } from "playwright";
import fs from "node:fs";
const browser = await chromium.launch();
const page = await browser.newPage();
const outside = new Set();
const log = [];
page.on("request", (r) => { const u = new URL(r.url()); if (/^http/.test(u.protocol) && u.hostname !== "localhost") outside.add(u.origin); });
page.on("console", (m) => log.push(m.text()));
const start = Date.now();
await page.goto("http://localhost:8008/");
let text = "", shown = null;
while (Date.now() - start < 15 * 60e3) {
  for (const f of page.frames()) {
    const t = await f.locator("#results").textContent({ timeout: 500 }).catch(() => null);
    if (t !== null && shown === null) shown = (Date.now() - start) / 1000;
    if (t && t.includes("DONE")) text = t;
  }
  if (text) break;
  await new Promise((r) => setTimeout(r, 1000));
}
const total = (Date.now() - start) / 1000;
await browser.close();
fs.writeFileSync("results/browser.txt", text);
fs.writeFileSync("results/browser-console.txt", log.slice(-200).join("\n"));
fs.writeFileSync("results/timing.json", JSON.stringify({ app_shown_s: shown, all_done_s: total, outside_requests: [...outside] }, null, 2));
if (!text) { console.error(log.slice(-40).join("\n")); process.exit(1); }
console.log(text);
