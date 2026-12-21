// Afprøv vejledningen på siden Ugesedler: for hver opgave trykkes "Udfyld siden for mig" (hver del), og
// målsiden skal vise et resultat uden "Tjek input" og uden R-fejl. Svarene skrives ud, så facit kan sammenlignes.
// Brug (appen skal køre på port 8765): node tools/tjek_ugesedler.mjs [uge, fx 3] [opgaver, fx 1,2,5]
// Opgaverne nummereres som i listen på siden (1, 2, 3 …). Porten til Chrome sættes med TJEK_PORT (standard 9341).
import { spawn } from "node:child_process";
import os from "node:os";
import path from "node:path";
const [,, onlyWeek, onlyProb] = process.argv;
const PORT = process.env.TJEK_PORT || "9341";
const chrome = spawn(process.env.CHROME || {
  win32: "C:/Program Files/Google/Chrome/Application/chrome.exe",
  darwin: "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
}[process.platform] || "google-chrome",
  ["--headless=new", "--remote-debugging-port=" + PORT, "--user-data-dir=" + path.join(os.tmpdir(), "cdp-uge" + PORT),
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

const go = () => ev(`document.querySelector('a[data-value="ugesedler"]').click()`);
const idle = async (max = 120000) => {
  let calm = 0;
  for (let t = 0; t < max; t += 250) {
    const busy = await ev(`document.documentElement.classList.contains("shiny-busy")`);
    calm = busy ? 0 : calm + 1;
    if (calm >= 4) return;
    await sleep(250);
  }
};
await go(); await sleep(1000);
const weeks = await ev(`Object.keys(document.getElementById("ugesedler-uge").selectize.options).sort((a, b) => a - b)`);
let fails = 0, total = 0;
for (const w of weeks) {
  if (onlyWeek && w !== onlyWeek) continue;
  await go(); await sleep(300);
  await ev(`document.getElementById("ugesedler-uge").selectize.setValue("${w}")`);
  await sleep(1000); await idle();
  const probs = await ev(`Object.keys(document.getElementById("ugesedler-opg").selectize.options).sort((a, b) => a - b)`);
  for (const p of probs) {
    if (onlyProb && !onlyProb.split(",").includes(p)) continue;
    await go(); await sleep(300);
    await ev(`document.getElementById("ugesedler-opg").selectize.setValue("${p}")`);
    await sleep(500); await idle();
    const title = await ev(`(document.querySelector("#ugesedler-main .ex-title") || {}).textContent || ""`);
    const n = await ev(`document.querySelectorAll('#ugesedler-main [data-spec]').length`);
    const katexErr = await ev(`document.querySelectorAll('#ugesedler-main .katex-error').length`);
    if (katexErr) { fails++; console.log(`FEJL uge ${w} opg ${p}: ${katexErr} KaTeX-fejl i teksten (${title.slice(0, 60)})`); }
    if (!n) { console.log(`     uge ${w} opg ${p}: (ingen udfyldning) ${title.slice(0, 70)}`); continue; }
    for (let k = 0; k < n; k++) {
      total++;
      await go(); await sleep(300);
      const page = await ev(`JSON.parse(document.querySelectorAll('#ugesedler-main [data-spec]')[${k}].dataset.spec).page`);
      jsErrors.length = 0;
      await ev(`exFill(document.querySelectorAll('#ugesedler-main [data-spec]')[${k}])`);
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
        }).slice(0, 10).join(" | ");
        return { err: err.join(" / "), res, ans };
      })()`);
      const bad = r.err || !r.res || jsErrors.length;
      if (bad) fails++;
      console.log(`${bad ? "FEJL" : "OK  "} uge ${w} opg ${p} del ${k + 1} (${page}): ${r.err || (jsErrors.length ? "JS: " + jsErrors[0] : r.ans.slice(0, 400))}`);
    }
  }
}
console.log(`\n${total} dele afprøvet, ${fails} med fejl`);
chrome.kill(); process.exit(0);
