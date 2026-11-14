// Tegn hver side i en eller flere PDF'er som PNG med Chrome (bruges af tools/klip_opgaver.py).
// Brug: node tools/pdf_sider.mjs <ud-mappe> <pdf> [pdf ...]
// Giver <ud-mappe>/<pdf-navn uden .pdf>_s<side>.png. Siden tegnes med 2x opløsning, så formlerne er skarpe.
import { spawn, execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
const [,, outDir, ...pdfs] = process.argv;
fs.mkdirSync(outDir, { recursive: true });
const chrome = spawn("C:/Program Files/Google/Chrome/Application/chrome.exe",
  ["--headless=new", "--remote-debugging-port=9338", "--user-data-dir=" + process.env.TEMP + "/cdp-pdfsider",
   "--window-size=1000,1300", "about:blank"], { stdio: "ignore" });
const sleep = ms => new Promise(r => setTimeout(r, ms));
let ver;
for (let i = 0; i < 50; i++) { try { ver = await (await fetch("http://127.0.0.1:9338/json/list")).json(); break; } catch { await sleep(200); } }
const ws = new WebSocket(ver.find(t => t.type === "page").webSocketDebuggerUrl);
await new Promise(r => ws.onopen = r);
let id = 0; const pending = {};
ws.onmessage = m => { const d = JSON.parse(m.data); if (d.id && pending[d.id]) { pending[d.id](d); delete pending[d.id]; } };
const send = (method, params = {}) => new Promise(r => { const i = ++id; pending[i] = r; ws.send(JSON.stringify({ id: i, method, params })); });
await send("Emulation.setDeviceMetricsOverride", { width: 1000, height: 1300, deviceScaleFactor: 2, mobile: false });
await send("Page.enable");
for (const pdf of pdfs) {
  const abs = path.resolve(pdf);
  // Antal sider: tæl sideskift i pdftotext-output (følger med Git for Windows)
  const n = (execFileSync("pdftotext", [abs, "-"]).toString().match(/\f/g) || []).length;
  const url = "file:///" + abs.replace(/\\/g, "/").split("/").map(encodeURIComponent).join("/").replace(/^([A-Za-z])%3A/, "$1:");
  const base = path.basename(pdf, ".pdf");
  for (let p = 1; p <= n; p++) {
    await send("Page.navigate", { url: "about:blank" });
    await sleep(300);
    await send("Page.navigate", { url: `${url}#page=${p}&zoom=110&toolbar=0&navpanes=0` });
    await sleep(3000);
    const r = await send("Page.captureScreenshot", { format: "png" });
    fs.writeFileSync(path.join(outDir, `${base}_s${p}.png`), Buffer.from(r.result.data, "base64"));
  }
  console.log(base, n, "sider");
}
chrome.kill(); process.exit(0);
