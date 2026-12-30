// Goes through the website like a visitor and compares it with ordinary R.
// Usage: node site/test.mjs            tests site/public
//        node site/test.mjs <address>  tests a running app
import { createRequire } from "node:module";
import fs from "node:fs";
import http from "node:http";
import path from "node:path";
const { chromium } = createRequire(import.meta.url)("playwright");

const files = "site/test-files/";
const shots = "site/test-output/";
const expected = JSON.parse(fs.readFileSync(files + "expected.json"));
fs.mkdirSync(shots, { recursive: true });
let failures = 0;
const check = (ok, what) => { if (!ok) failures++; console.log(ok ? "ok  " : "FAIL", what); };

// A web server that records every request and shares 25 megabits per second
// between all downloads, like a normal home connection.
const requests = [];
let slow = true, free = 0;
const types = { ".html": "text/html", ".js": "text/javascript", ".mjs": "text/javascript", ".css": "text/css",
  ".json": "application/json", ".wasm": "application/wasm" };
const server = http.createServer(async (q, r) => {
  let body = "";
  for await (const part of q) body += part;
  const entry = { method: q.method, url: decodeURIComponent(q.url), body, bytes: 0, from: q.headers.referer };
  requests.push(entry);
  let file = path.join("site/public", decodeURIComponent(new URL(q.url, "http://x").pathname));
  if (fs.existsSync(file) && fs.statSync(file).isDirectory()) file = path.join(file, "index.html");
  if (!fs.existsSync(file)) return r.writeHead(404).end();
  const data = fs.readFileSync(file);
  r.writeHead(200, { "content-type": types[path.extname(file)] || "application/octet-stream",
    "content-length": data.length, "cache-control": "max-age=600" });
  if (q.method === "HEAD") return r.end();
  // The page may read only the start of a file and then stop.
  for (let i = 0; i < data.length && !r.destroyed; i += 65536) {
    const chunk = data.subarray(i, i + 65536);
    if (slow) {
      free = Math.max(free, Date.now()) + chunk.length * 8 / 25e6 * 1000;
      await new Promise((f) => setTimeout(f, free - Date.now()));
    }
    if (r.destroyed) break;
    // Waits until the browser takes it, so that a stopped download is noticed.
    if (!r.write(chunk)) await Promise.race([new Promise((f) => r.once("drain", f)), new Promise((f) => r.once("close", f))]);
    entry.bytes += chunk.length;
  }
  r.end();
});
const megabytes = (from) => (requests.slice(from).reduce((s, q) => s + q.bytes, 0) / 1e6).toFixed(0);
let address = process.argv[2];
if (!address) {
  await new Promise((f) => server.listen(8008, f));
  address = "http://localhost:8008/";
}

// A profile on disk, so that files are cached the way they are for a visitor.
const context = await chromium.launchPersistentContext(fs.mkdtempSync("/tmp/visitor-"), { viewport: { width: 1000, height: 900 }, acceptDownloads: true });
const page = await context.newPage();
// Posit Connect Cloud may add its own scripts to the fast version.
const posit = (u) => new URL(address).host.endsWith(".posit.cloud") && /\.posit\.(cloud|co)$/.test(u.host);
const outside = new Set(), log = [];
context.on("request", (q) => { const u = new URL(q.url()); if (/^(http|ws)/.test(u.protocol) && u.origin !== new URL(address).origin && u.host !== new URL(address).host && !posit(u)) outside.add(q.method() + " " + q.url()); });
// Whether the web server compresses the largest file.
page.on("response", (r) => { if (r.url().endsWith("R.wasm")) console.log("     R.wasm: encoding", r.headers()["content-encoding"], "size", r.headers()["content-length"]); });
page.on("console", (m) => log.push(m.text()));
page.on("pageerror", (e) => log.push("ERROR " + e.message));

// The app sits in a frame on the website, and in the page itself with run_app().
async function open(p) {
  const start = Date.now();
  await p.goto(address);
  if (!process.argv[2]) check(await p.locator("#loading").isVisible(), "a loading message shows");
  while (Date.now() - start < 300e3) {
    for (const f of p.frames()) if (await f.locator("#example.shiny-bound-input").count().catch(() => 0)) {
      await p.locator("#loading").waitFor({ state: "detached" });
      return { app: f, seconds: (Date.now() - start) / 1000 };
    }
    await p.waitForTimeout(250);
  }
  console.log(log.slice(-40).join("\n"));
  throw new Error("The app did not start.");
}
const idle = (a) => a.waitForFunction(() => !document.documentElement.classList.contains("shiny-busy"), null, { timeout: 300e3 });
// Loading a file clears the old results, so these are new ones.
const done = (a) => a.locator(".comparison, #problem .problem").first().waitFor({ timeout: 300e3 }).then(() => settle(a));
const settle = async (a) => { await a.page().waitForTimeout(700); await idle(a); };

try {
  let { app, seconds } = await open(page);
  console.log(`First visit: ready after ${seconds.toFixed(1)} seconds, ${megabytes(0)} MB downloaded.`);
  console.log("     largest: " + [...requests].sort((a, b) => b.bytes - a.bytes).slice(0, 12).map((q) => `${path.basename(q.url)} ${(q.bytes / 1e6).toFixed(1)}`).join(", "));
  for (const q of requests.filter((q) => /R\.wasm|data\.gz/.test(q.url))) console.log("     " + q.method, q.url, "from", q.from);

  for (const s of expected) {
    await app.setInputFiles("#file", files + s.file);
    await app.getByText(`${s.file} has`).waitFor({ timeout: 120e3 });
    await settle(app);
    check(await app.locator("#items input:checked").count() === 6, `${s.file}: all six items are picked at first`);
    await app.check("#reverse input[value=privateword2]");
    for (const c of await app.locator("#coefficient input").all()) await c.setChecked(s.coefficient.includes(await c.getAttribute("value")));
    await settle(app);
    for (const c of await app.locator("#packages input:enabled").all()) await c.setChecked(s.packages.includes(await c.getAttribute("value")));
    await settle(app);
    if (s.subscales) {
      await app.selectOption("#n_subscales", "2");
      await app.locator("select[id^=subscale_]").nth(5).waitFor();
      for (let i = 0; i < 6; i++) await app.locator("select[id^=subscale_]").nth(i).selectOption(i < 3 ? "1" : "2");
      await settle(app);
    }
    const start = Date.now();
    await app.click("#compare");
    await done(app);
    const values = await app.locator(".comparison .value").allTextContents();
    check(JSON.stringify(values) === JSON.stringify(s.values), `${s.packages} ${s.coefficient}: ${values} (ordinary R: ${s.values})`);
    console.log(`     took ${((Date.now() - start) / 1000).toFixed(1)} seconds`);
    const intervals = await app.locator(".intervals .range").allTextContents();
    check(JSON.stringify(intervals) === JSON.stringify(s.intervals), `intervals: ${intervals} (ordinary R: ${s.intervals})`);
    if (s.subscales) {
      check(await app.locator(".subscale").count() === 2, "each subscale has its own results");
      await page.screenshot({ path: shots + "subscales.png", fullPage: true });
      await app.selectOption("#n_subscales", "0");
      await settle(app);
    }
    const warned = await app.locator("#results .problem").allInnerTexts();
    check(warned.length === 0, `no warnings are shown ${warned.join(" | ")}`);
    if (s === expected[0]) {
      slow = false;
      for (const [q, v] of [["ordered", "yes"], ["one_thing", "yes"], ["score", "total"], ["reversed_ok", "yes"]]) await app.check(`#${q} input[value=${v}]`);
      await settle(app);
      await app.waitForFunction(() => /Conflict|Best option/.test(document.querySelector("#advice").innerText), null, { timeout: 60e3 });
      console.log("     " + (await app.locator("#advice").innerText()).replaceAll("\n", "\n     "));
      const before = Date.now();
      await app.getByText("What each item adds").click();
      await app.click("#show_items");
      await app.locator("#items_table table").nth(2).waitFor({ timeout: 300e3 });
      check(await app.locator("#items_table table").nth(1).locator("tbody tr").count() === 6, `item statistics show, ${((Date.now() - before) / 1000).toFixed(1)} seconds`);
      await settle(app);
      await page.screenshot({ path: shots + "wide.png", fullPage: true });
      const text = await app.locator("#versions").innerText();
      check(s.packages.every((p) => text.includes(p + " ")), text.split("\n")[0]);
      for (const [id, word] of [["report", "<h1>Second Opinion</h1>"], ["code", "library(secondopinion)"]]) {
        const [d] = await Promise.all([page.waitForEvent("download", { timeout: 60e3 }), app.click("#" + id)]);
        await d.saveAs(shots + d.suggestedFilename());
        check(fs.readFileSync(shots + d.suggestedFilename(), "utf8").includes(word), `${d.suggestedFilename()} downloads`);
      }
      await app.uncheck("#items input[value=privateword6]");
      await settle(app);
      check((await app.locator("#stale").innerText()).includes("Compare again"), "old results are marked after a change");
    }
  }

  for (const c of await app.locator("#coefficient input").all()) await c.setChecked(await c.getAttribute("value") === "categorical_omega");
  await settle(app);
  const off = await app.locator("#packages input:disabled").evaluateAll((e) => e.map((i) => i.value));
  check(["psych", "ltm", "coefficientalpha"].every((p) => off.includes(p)) && !off.includes("semTools"), `greyed out for categorical omega: ${off}`);

  // The same page, for a confirmatory factor analysis with one package that has
  // to be loaded first.
  const cfa = JSON.parse(fs.readFileSync(files + "expected-cfa.json"));
  await app.check("#analysis input[value=cfa]");
  await app.selectOption("#n_subscales", "2");
  // The groups made for the subscales are still there, so take one item out.
  await app.locator("select[id^=subscale_]").nth(5).waitFor();
  await app.locator("select[id^=subscale_]").nth(5).selectOption("0");
  await settle(app);
  await app.click("#compare");
  await settle(app);
  check((await app.locator("#problem").innerText()).includes("Put every item in a factor"), "items without a factor are named");
  for (let i = 0; i < 6; i++) await app.locator("select[id^=subscale_]").nth(i).selectOption(i < 3 ? "1" : "2");
  await settle(app);
  for (const p of ["lavaan", "sem"]) check(await app.locator(`#packages input[value=${p}]`).isChecked(), `${p} is picked for the factor analysis`);
  if (await app.locator("#packages input[value=OpenMx]").isEnabled()) await app.uncheck("#packages input[value=OpenMx]");
  await settle(app);
  const began = Date.now();
  await app.click("#compare");
  await app.locator(".cfa").waitFor({ timeout: 300e3 });
  await settle(app);
  console.log(`     took ${((Date.now() - began) / 1000).toFixed(1)} seconds`);
  const cells = await app.locator(".cfa tbody td").allTextContents();
  check(JSON.stringify(cells) === JSON.stringify(cfa.cells), `factor analysis: ${cells.slice(0, 20)} (ordinary R: ${cfa.cells.slice(0, 20)})`);
  for (const [q, v] of [["ordered", "yes"], ["know_groups", "yes"], ["same_people", "no"]]) await app.check(`#cfa_${q} input[value=${v}]`);
  await settle(app);
  await app.waitForFunction(() => /What this means:/.test(document.querySelector("#advice").innerText), null, { timeout: 60e3 });
  console.log("     " + (await app.locator("#advice").innerText()).replaceAll("\n", "\n     "));
  check((await app.locator("#sentence").innerText()).includes("confirmatory factor analysis"), "the sentence describes the factor analysis");
  check(!(await app.locator("#show_items").isVisible()), "item statistics are only for reliability");
  await page.screenshot({ path: shots + "cfa.png", fullPage: true });
  await page.setViewportSize({ width: 375, height: 800 });
  await settle(app);
  const narrow = await app.evaluate(() => document.documentElement.scrollWidth);
  check(narrow <= 375, `the factor analysis fits a phone (${narrow})`);
  await page.screenshot({ path: shots + "cfa-phone.png", fullPage: true });
  await page.setViewportSize({ width: 1000, height: 900 });
  // Ordered categories, where OpenMx is available.
  if (await app.locator("#packages input[value=OpenMx]").isEnabled()) {
    const ordered = JSON.parse(fs.readFileSync(files + "expected-ordered.json"));
    await app.check("#items_as input[value=ordered]");
    await settle(app);
    for (const c of await app.locator("#packages input:enabled").all()) await c.setChecked(["lavaan", "OpenMx"].includes(await c.getAttribute("value")));
    await settle(app);
    const start = Date.now();
    await app.click("#compare");
    await app.waitForFunction(() => document.querySelector("#problem .problem") || (document.querySelector(".cfa") && !document.querySelector("#stale")?.innerText), null, { timeout: 300e3 });
    await settle(app);
    const cells = await app.locator(".cfa tbody td").allTextContents();
    check(JSON.stringify(cells) === JSON.stringify(ordered.cells), `lavaan,OpenMx with ordered categories: ${cells.length} numbers, ${((Date.now() - start) / 1000).toFixed(1)} seconds ${await app.locator("#problem").innerText()}`);
    await page.screenshot({ path: shots + "cfa-ordered.png", fullPage: true });
  } else if (/127\.0\.0\.1|posit\.cloud/.test(process.argv[2])) check(false, "OpenMx is available on the server");
  // Exploratory, with the suggested number of factors first.
  const efa = JSON.parse(fs.readFileSync(files + "expected-efa.json"));
  await app.check("#analysis input[value=efa]");
  await settle(app);
  let from = Date.now();
  await app.click("#suggest");
  await app.locator("#count table").waitFor({ timeout: 300e3 });
  await settle(app);
  const counts = await app.locator("#count tbody td").allTextContents();
  check(JSON.stringify(counts) === JSON.stringify(efa.counts), `suggested factors: ${counts} (ordinary R: ${efa.counts}), ${((Date.now() - from) / 1000).toFixed(1)} seconds`);
  await app.selectOption("#n_factors", "2");
  for (const packages of efa.runs) {
    for (const c of await app.locator("#packages input:enabled").all()) await c.setChecked(packages.names.includes(await c.getAttribute("value")));
    await settle(app);
    from = Date.now();
    await app.click("#compare");
    await app.waitForFunction(() => document.querySelector(".efa") && !document.querySelector("#stale")?.innerText, null, { timeout: 300e3 });
    await settle(app);
    const cells = await app.locator(".efa tbody td").allTextContents();
    check(JSON.stringify(cells) === JSON.stringify(packages.cells), `${packages.names}: ${cells.slice(0, 16)} (ordinary R: ${packages.cells.slice(0, 16)}), ${((Date.now() - from) / 1000).toFixed(1)} seconds`);
    console.log("     " + (await app.locator(".efa dd").allInnerTexts()).join("\n     "));
  }
  for (const [q, v] of [["ordered", "no"], ["know_groups", "no"], ["related", "yes"]]) await app.check(`#efa_${q} input[value=${v}]`);
  await settle(app);
  check((await app.locator("#advice").innerText()).includes("lets the factors correlate"), "the advice names a rotation");
  await page.screenshot({ path: shots + "efa.png", fullPage: true });
  // Item response theory, with an answer key and then with ordered answers.
  let file = null;
  for (const run of JSON.parse(fs.readFileSync(files + "expected-irt.json"))) {
    await app.check("#analysis input[value=irt]");
    if (run.file !== file) {
      await app.setInputFiles("#file", files + run.file);
      await app.getByText(`${run.file} has`).waitFor({ timeout: 120e3 });
      await settle(app);
      await app.click("#all_items");
      await app.fill("#key", run.file === "test.csv" ? "BADCABDC" : "");
      if (run.file !== "test.csv") await app.check("#reverse input[value=privateword2]");
      await app.waitForTimeout(1000);
      await settle(app);
      const guess = await app.locator("#model input:checked").getAttribute("value");
      check(guess === run.model, `first model for ${run.file}: ${guess}, ${await app.locator("#model_note").innerText()}`);
      file = run.file;
    }
    await app.check(`#model input[value="${run.model}"]`);
    await settle(app);
    for (const c of await app.locator("#packages input:enabled").all()) await c.setChecked(run.names.includes(await c.getAttribute("value")));
    await settle(app);
    from = Date.now();
    await app.click("#compare");
    await app.waitForFunction(() => document.querySelector("#problem .problem") || (document.querySelector(".irt") && !document.querySelector("#stale")?.innerText), null, { timeout: 300e3 });
    await settle(app);
    console.log("     " + await app.locator("#problem").innerText());
    const cells = await app.locator(".irt tbody td").allTextContents();
    const off = cells.map((c, i) => [c, run.cells[i]]).filter(([a, b]) => a !== b);
    // The browser has an older mirt, so the last digit may move by one.
    check(cells.length === run.cells.length && off.every(([a, b]) => Math.abs(a - b) < 0.0021), `${run.names} ${run.model}: ${cells.length} numbers, ${off.length} not identical ${off.slice(0, 8).join(" ")}, ${((Date.now() - from) / 1000).toFixed(1)} seconds`);
    console.log("     " + (await app.locator(".irt dd").allInnerTexts()).join("\n     "));
    check(await app.locator(".irt figure").count() > 0, "the item curves show");
    await page.screenshot({ path: shots + `irt-${run.model}.png`, fullPage: true });
  }
  for (const [q, v] of [["right_wrong", "no"], ["guessing", "no"], ["same_weight", "no"], ["one_thing", "yes"]]) await app.check(`#irt_${q} input[value=${v}]`);
  await settle(app);
  await app.waitForFunction(() => /What this means:/.test(document.querySelector("#advice").innerText), null, { timeout: 60e3 });
  check((await app.locator("#sentence").innerText()).includes("graded response"), "the sentence describes the model");
  await page.setViewportSize({ width: 375, height: 800 });
  await settle(app);
  const slim = await app.evaluate(() => document.documentElement.scrollWidth);
  check(slim <= 375, `item response theory fits a phone (${slim})`);
  await page.setViewportSize({ width: 1000, height: 900 });
  await app.check("#analysis input[value=reliability]");
  await app.selectOption("#n_subscales", "0");
  await settle(app);
  check(await app.locator("#packages input[value=psych]").count() === 1, "the reliability packages come back");

  for (const f of ["empty.csv", "notes.docx"]) {
    await app.setInputFiles("#file", files + f);
    await app.locator("#problem .problem").waitFor({ timeout: 30e3 });
    await settle(app);
    console.log(`     ${f}: ${await app.locator("#problem").innerText()}`);
    check(!(await app.locator("#compare").isVisible()), `${f} gives a message`);
    await app.click("#example");
    await settle(app);
  }
  const start = Date.now();
  await app.setInputFiles("#file", files + "big.csv");
  await app.getByText("44000 rows").waitFor({ timeout: 60e3 });
  await settle(app);
  await app.click("#no_items");
  await settle(app);
  for (let i = 1; i <= 6; i++) await app.check(`#items input[value=privateword${i}]`);
  await app.check("#coefficient input[value=alpha]");
  await app.uncheck("#coefficient input[value=categorical_omega]");
  await settle(app);
  for (const c of await app.locator("#packages input:enabled").all()) await c.setChecked(["psych", "semTools"].includes(await c.getAttribute("value")));
  await settle(app);
  await app.click("#compare");
  await done(app);
  const problem = await app.locator("#problem").innerText();
  if (problem) console.log("     " + problem);
  check(await app.locator(".comparison .value").count() === 2, `a ${(fs.statSync(files + "big.csv").size / 1e6).toFixed(1)} MB file gives a result, ${((Date.now() - start) / 1000).toFixed(0)} seconds`);

  // A second visit, at phone width, with the keyboard only.
  slow = true;
  const visit = requests.length;
  await page.close();
  const phone = await context.newPage();
  phone.on("filechooser", () => {}); // makes Playwright watch for it from the start
  await phone.setViewportSize({ width: 375, height: 800 });
  ({ app, seconds } = await open(phone));
  console.log(`Second visit: ready after ${seconds.toFixed(1)} seconds, ${megabytes(visit)} MB downloaded.`);
  slow = false;
  const tabTo = async (selector) => {
    for (let i = 0; i < 80; i++) {
      await phone.keyboard.press("Tab");
      if (await app.evaluate((s) => !!document.activeElement?.matches(s), selector)) return;
    }
    throw new Error("The keyboard can't reach " + selector);
  };
  await tabTo("#file");
  const [chooser] = await Promise.all([phone.waitForEvent("filechooser"), phone.keyboard.press("Enter")]);
  await chooser.setFiles(files + "small.csv");
  await app.locator("#reverse input").first().waitFor();
  await settle(app);
  await tabTo("#reverse input[value=privateword2]");
  await phone.keyboard.press("Space");
  await tabTo("#coefficient input[value=omega]");
  await phone.keyboard.press("Space");
  await settle(app);
  await tabTo("#compare");
  await phone.keyboard.press("Enter");
  await done(app);
  const values = await app.locator(".comparison .value").allTextContents();
  check(JSON.stringify(values) === JSON.stringify(expected[0].values), "the keyboard alone reaches the same results");
  for (const q of ["ordered", "one_thing", "score", "reversed_ok"]) { await tabTo(`#${q} input`); await phone.keyboard.press("Space"); }
  await settle(app);
  check(await app.locator("#advice h2").innerText() !== "", "the keyboard alone answers the questions");
  const width = await app.evaluate(() => document.documentElement.scrollWidth);
  if (width > 375) console.log("     too wide: " + await app.evaluate(() => `window ${innerWidth}, ` + [...document.querySelectorAll("*")].filter((e) => e.scrollWidth > innerWidth || e.getBoundingClientRect().right > innerWidth + 1).slice(0, 12).map((e) => `${e.tagName}#${e.id}.${e.className} ${e.scrollWidth} ${Math.round(e.getBoundingClientRect().right)} ${getComputedStyle(e).overflowX}`).join("; ")));
  check(width <= 375, `no sideways scrolling at phone width (${width})`);
  await phone.screenshot({ path: shots + "phone.png", fullPage: true });

  if (!process.argv[2]) {
    const sent = requests.filter((q) => !["GET", "HEAD"].includes(q.method) || q.body || /privateword/.test(q.url));
    check(sent.length === 0, `none of ${requests.length} requests carries data ${sent.map((q) => q.method + " " + q.url)}`);
  }
  check(outside.size === 0, `no other website is contacted ${[...outside]}`);
} catch (e) {
  check(false, e.message);
  console.log(log.slice(-40).join("\n"));
  await context.pages().at(-1)?.screenshot({ path: shots + "failed.png", fullPage: true }).catch(() => {});
}
await context.close();
server.close();
process.exit(failures ? 1 : 0);
