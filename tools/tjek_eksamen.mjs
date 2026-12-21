// Afprøv vejledningen på siden Eksamenssæt: for hver opgave trykkes "Udfyld siden for mig" (hver del), og
// målsiden skal vise et resultat uden "Tjek input" og uden R-fejl.
// Brug (appen skal køre på port 8765): node tools/tjek_eksamen.mjs [sæt, fx Sommer_2025] [opgaver, fx 9,10,11]
// Skriver én linje pr. del og til sidst antallet af fejl. Kræver Node 22+ og Chrome.
import { spawn } from "node:child_process";
import os from "node:os";
import path from "node:path";
const [,, onlySet, onlyProb] = process.argv;
// Porten til Chrome kan ændres med TJEK_PORT, hvis en gammel Chrome stadig optager 9339
const PORT = process.env.TJEK_PORT || "9339";
const chrome = spawn(process.env.CHROME || {
  win32: "C:/Program Files/Google/Chrome/Application/chrome.exe",
  darwin: "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
}[process.platform] || "google-chrome",
  ["--headless=new", "--remote-debugging-port=" + PORT + "", "--user-data-dir=" + path.join(os.tmpdir(), "cdp-eksamen" + PORT),
   "--window-size=1366,900", "about:blank"], { stdio: "ignore" });
const sleep = ms => new Promise(r => setTimeout(r, ms));
let ver;
for (let i = 0; i < 50; i++) { try { ver = await (await fetch("http://127.0.0.1:" + PORT + "/json/list")).json(); break; } catch { await sleep(200); } }
const ws = new WebSocket(ver.find(t => t.type === "page").webSocketDebuggerUrl);
await new Promise(r => ws.onopen = r);
let id = 0; const pending = {}; const jsErrors = [];
ws.onmessage = m => {
  const d = JSON.parse(m.data);
  if (d.id && pending[d.id]) { pending[d.id](d); delete pending[d.id]; }
  if (d.method === "Runtime.exceptionThrown") jsErrors.push((d.params.exceptionDetails.exception?.description || d.params.exceptionDetails.text).slice(0, 160));
};
const send = (method, params = {}) => new Promise(r => { const i = ++id; pending[i] = r; ws.send(JSON.stringify({ id: i, method, params })); });
const ev = async expr => (await send("Runtime.evaluate", { expression: expr, returnByValue: true, awaitPromise: true })).result.result.value;
await send("Runtime.enable");
await send("Network.enable");
await send("Network.setCacheDisabled", { cacheDisabled: true });
await send("Page.enable");
await send("Page.navigate", { url: "http://127.0.0.1:8765" });
await sleep(5000);

const goEksamen = () => ev(`document.querySelector('a[data-value="eksamen"]').click()`);
// Vent, til Shiny er færdig med at regne (fx multiple choice-simuleringer), før næste skridt
const idle = async (max = 120000) => {
  let calm = 0;
  for (let t = 0; t < max; t += 250) {
    const busy = await ev(`document.documentElement.classList.contains("shiny-busy")`);
    calm = busy ? 0 : calm + 1;
    if (calm >= 4) return;
    await sleep(250);
  }
};
await goEksamen();
await sleep(1000);
// Alle sæt: læs dem fra valglisten for hver termin
const sets = [];
for (const termin of ["Vinter", "Sommer"]) {
  await ev(`(() => { const r = document.querySelector('input[name="eksamen-termin"][value="${termin}"]'); r.checked = true; $(r).trigger("change"); })()`);
  await sleep(800);
  const s = await ev(`Object.keys(document.getElementById("eksamen-aar").selectize.options)`);
  for (const x of s) sets.push([termin, x]);
}
let fails = 0, total = 0;
for (const [termin, saet] of sets) {
  if (onlySet && saet !== onlySet) continue;
  await goEksamen(); await sleep(300);
  await ev(`(() => { const r = document.querySelector('input[name="eksamen-termin"][value="${termin}"]'); r.checked = true; $(r).trigger("change"); })()`);
  await sleep(800);
  await ev(`document.getElementById("eksamen-aar").selectize.setValue("${saet}")`);
  await sleep(1000);
  const probs = await ev(`Object.keys(document.getElementById("eksamen-opg").selectize.options).sort((a, b) => a - b)`);
  for (const p of probs) {
    if (onlyProb && !onlyProb.split(",").includes(p)) continue;
    await goEksamen(); await sleep(300);
    await ev(`document.getElementById("eksamen-opg").selectize.setValue("${p}")`);
    await sleep(500); await idle();
    for (let w = 0; w < 40 && !(await ev(`(document.querySelector("#eksamen-main .ex-title") || {}).textContent?.includes("Opgave ${p}") && document.querySelector("#eksamen-main .ex-title").textContent.includes("${saet.match(/\d{4}/)[0]}")`)); w++) await sleep(250);
    const n = await ev(`document.querySelectorAll('#eksamen-main [data-spec]').length`);
    if (!n) { console.log(`${saet} ${p}: (ingen udfyldning)`); continue; }
    for (let k = 0; k < n; k++) {
      total++;
      await goEksamen(); await sleep(300);
      const page = await ev(`JSON.parse(document.querySelectorAll('#eksamen-main [data-spec]')[${k}].dataset.spec).page`);
      jsErrors.length = 0;
      await ev(`exFill(document.querySelectorAll('#eksamen-main [data-spec]')[${k}])`);
      await sleep(1500); await idle();
      const r = await ev(`(() => {
        const pane = document.querySelector('.tab-pane.active[data-value="${page}"]');
        if (!pane) return { err: "siden blev ikke åbnet" };
        const vis = el => el.offsetParent !== null;
        const err = Array.from(pane.querySelectorAll('.result-error, .shiny-output-error')).filter(vis).map(e => e.textContent.trim().slice(0, 200));
        const res = Array.from(pane.querySelectorAll('.result')).filter(vis).length;
        const ans = Array.from(pane.querySelectorAll('.answer')).filter(vis).map(e => {
          const tex = Array.from(e.querySelectorAll("annotation")).map(a => a.textContent).join(" ");
          return (tex || e.textContent).trim().replace(/\\s+/g, " ");
        }).join(" | ");
        return { err: err.join(" / "), res, ans };
      })()`);
      const bad = r.err || !r.res || jsErrors.length;
      if (bad) fails++;
      console.log(`${bad ? "FEJL" : "OK  "} ${saet} opg ${p} del ${k + 1} (${page}): ${r.err || (jsErrors.length ? "JS: " + jsErrors[0] : (process.env.TJEK_ALT ? r.ans : r.ans.slice(0, 140)))}`);
    }
  }
}
console.log(`\n${total} dele afprøvet, ${fails} med fejl`);
chrome.kill(); process.exit(0);
