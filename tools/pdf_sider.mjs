// Tegn hver side i en eller flere PDF'er som PNG med Chrome (bruges af tools/klip_opgaver.py).
// Brug: node tools/pdf_sider.mjs <ud-mappe> <pdf> <antal sider> [<pdf> <antal sider> ...]
// Giver <ud-mappe>/<pdf-navn uden .pdf>_s<side>.png. Siden tegnes med 2x opløsning, så formlerne er skarpe.
import { spawn } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { pathToFileURL } from "node:url";
const [,, outDir, ...args] = process.argv;
fs.mkdirSync(outDir, { recursive: true });
const CHROME = process.env.CHROME || {
  win32: "C:/Program Files/Google/Chrome/Application/chrome.exe",
  darwin: "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
}[process.platform] || "google-chrome";
const chrome = spawn(CHROME,
  ["--headless=new", "--remote-debugging-port=9338", "--user-data-dir=" + path.join(os.tmpdir(), "cdp-pdfsider"),
   "--window-size=1000,1300", "--force-device-scale-factor=2", "about:blank"], { stdio: "ignore" });
const sleep = ms => new Promise(r => setTimeout(r, ms));
let ver;
for (let i = 0; i < 50; i++) { try { ver = await (await fetch("http://127.0.0.1:9338/json/list")).json(); break; } catch { await sleep(200); } }
const ws = new WebSocket(ver.find(t => t.type === "page").webSocketDebuggerUrl);
await new Promise(r => ws.onopen = r);
let id = 0; const pending = {};
ws.onmessage = m => { const d = JSON.parse(m.data); if (d.id && pending[d.id]) { pending[d.id](d); delete pending[d.id]; } };
const send = (method, params = {}) => new Promise(r => { const i = ++id; pending[i] = r; ws.send(JSON.stringify({ id: i, method, params })); });
await send("Page.enable");
for (let k = 0; k < args.length; k += 2) {
  // Antal sider kommer fra tools/klip_opgaver.py, som læser dem med tools/pdf_tekst.py
  const pdf = args[k], n = Number(args[k + 1]);
  const url = pathToFileURL(path.resolve(pdf)).href;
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
