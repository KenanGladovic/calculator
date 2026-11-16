// Besøg alle sider i appen og tjek, at hver side viser et resultat uden fejl.
// Brug (appen skal køre på port 8765): node tools/tjek_sider.mjs [ud.json]. Kræver Node 22+ og Chrome.
import { spawn } from "node:child_process";
import fs from "node:fs";
const out = process.argv[2];
const chrome = spawn("C:/Program Files/Google/Chrome/Application/chrome.exe",
  ["--headless=new", "--remote-debugging-port=9334", "--user-data-dir=" + process.env.TEMP + "/cdp-prof2", "--window-size=1366,900", "about:blank"], { stdio: "ignore" });
const sleep = ms => new Promise(r => setTimeout(r, ms));
let ver;
for (let i = 0; i < 50; i++) { try { ver = await (await fetch("http://127.0.0.1:9334/json/list")).json(); break; } catch { await sleep(200); } }
const tgt = ver.find(t => t.type === "page");
const ws = new WebSocket(tgt.webSocketDebuggerUrl);
await new Promise(r => ws.onopen = r);
let id = 0; const pending = {}; const logs = [];
ws.onmessage = m => {
  const d = JSON.parse(m.data);
  if (d.id && pending[d.id]) { pending[d.id](d); delete pending[d.id]; }
  if (d.method === "Runtime.exceptionThrown") logs.push("JS-fejl: " + (d.params.exceptionDetails.exception?.description || d.params.exceptionDetails.text).slice(0, 200));
  if (d.method === "Runtime.consoleAPICalled" && d.params.type === "error") logs.push("console.error: " + d.params.args.map(a => a.value || a.description || "").join(" ").slice(0, 200));
};
const send = (method, params = {}) => new Promise(r => { const i = ++id; pending[i] = r; ws.send(JSON.stringify({ id: i, method, params })); });
const ev = async expr => (await send("Runtime.evaluate", { expression: expr, returnByValue: true, awaitPromise: true })).result.result.value;
await send("Runtime.enable");
await send("Page.enable");
await send("Page.navigate", { url: "http://127.0.0.1:8765" });
await sleep(5000);
const pages = await ev(`Array.from(document.querySelectorAll('a[data-value]')).map(a => a.dataset.value).filter((v, i, a) => a.indexOf(v) === i)`);
const res = [];
for (const p of pages) {
  await ev(`document.querySelector('a[data-value="${p}"]').click()`);
  await sleep(2500);
  const r = await ev(`(() => {
    const pane = document.querySelector('.tab-pane.active[data-value="${p}"]') || document.querySelector('.tab-pane.active');
    const vis = el => el.offsetParent !== null;
    const errs = Array.from(pane.querySelectorAll('.shiny-output-error')).filter(vis).map(e => e.textContent.trim().slice(0, 160));
    const calcErr = Array.from(pane.querySelectorAll('.result-error')).filter(vis).map(e => e.textContent.trim().slice(0, 160));
    return { page: "${p}", results: Array.from(pane.querySelectorAll('.result')).filter(vis).length,
             answers: Array.from(pane.querySelectorAll('.answer')).filter(vis).length,
             katexErr: pane.querySelectorAll('.katex-error').length, errs, calcErr,
             chars: pane.textContent.length, text: pane.innerText, inputs: Array.from(pane.querySelectorAll("input, select, textarea")).filter(vis).length, panels: Array.from(pane.querySelectorAll("[data-display-if]")).map(e => e.getAttribute("data-display-if") + " => " + vis(e)) };
  })()`);
  res.push(r);
}
const real = res.filter(r => /^[a-z]+$/.test(r.page) && !["find", "input", "read", "phi", "phiinv", "choose", "minn", "rfun", "guide", "notes", "eksamen", "ugesedler"].includes(r.page)); const bad = real.filter(r => r.errs.length || r.calcErr.length || r.katexErr || !r.results);
console.log(res.map(r => `${r.page.padEnd(10)} resultater=${r.results} svar=${String(r.answers).padStart(2)} tegn=${r.chars}` + (r.errs.length ? "  FEJL: " + r.errs.join(" | ") : "") + (r.calcErr.length ? "  Tjek input: " + r.calcErr.join(" | ") : "") + (r.katexErr ? "  KaTeX-fejl: " + r.katexErr : "")).join("\n"));
console.log(`\n${res.length} sider, ${bad.length} med problemer` + (logs.length ? "\n" + [...new Set(logs)].join("\n") : ", ingen JS-fejl"));
if (out) fs.writeFileSync(out, JSON.stringify(res, null, 1));
chrome.kill(); process.exit(0);
