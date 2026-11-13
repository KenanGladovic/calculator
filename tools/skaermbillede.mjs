// Tag et skærmbillede af én side i appen (appen skal køre på port 8765).
// Brug: node tools/skaermbillede.mjs <side-id> <ud.png> [JavaScript der køres først] [højde]
// Side-id er id'et i R/registry.R, fx two, jpdf eller estim. Kræver Node 22+ og Chrome.
import { spawn } from "node:child_process";
const [,, page, out, pre = "", height = "768"] = process.argv;
const chrome = spawn("C:/Program Files/Google/Chrome/Application/chrome.exe",
  ["--headless=new", "--remote-debugging-port=9333", "--user-data-dir=" + process.env.TEMP + "/cdp-prof", "--window-size=1366," + height, "about:blank"], { stdio: "ignore" });
const sleep = ms => new Promise(r => setTimeout(r, ms));
let ver;
for (let i = 0; i < 50; i++) { try { ver = await (await fetch("http://127.0.0.1:9333/json/list")).json(); break; } catch { await sleep(200); } }
const tgt = ver.find(t => t.type === "page");
const ws = new WebSocket(tgt.webSocketDebuggerUrl);
await new Promise(r => ws.onopen = r);
let id = 0; const pending = {};
ws.onmessage = m => { const d = JSON.parse(m.data); if (d.id && pending[d.id]) { pending[d.id](d); delete pending[d.id]; } };
const send = (method, params = {}) => new Promise(r => { const i = ++id; pending[i] = r; ws.send(JSON.stringify({ id: i, method, params })); });
await send("Emulation.setDeviceMetricsOverride", { width: 1366, height: +height, deviceScaleFactor: 1, mobile: false });
await send("Page.enable");
await send("Page.navigate", { url: "http://127.0.0.1:8765" });
await sleep(4000);
await send("Runtime.evaluate", { expression: `document.querySelector('a[data-value="${page}"]').click()` });
await sleep(1500);
await send("Runtime.evaluate", { expression: `document.querySelectorAll(".dropdown-menu.show,.dropdown-toggle.show").forEach(e => e.classList.remove("show")); document.activeElement.blur()` });
await sleep(2500);
if (pre) { await send("Runtime.evaluate", { expression: pre }); await sleep(3500); }
const r = await send("Page.captureScreenshot", { format: "png" });
const fs = await import("node:fs");
fs.writeFileSync(out, Buffer.from(r.result.data, "base64"));
chrome.kill(); process.exit(0);
