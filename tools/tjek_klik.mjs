// Prøv "+ Tilføj" og × på To hændelser og en side med spørgsmål, og skift af felter på et par sider.
// Brug (appen skal køre på port 8765): node tools/tjek_klik.mjs
import { spawn } from "node:child_process";
const chrome = spawn("C:/Program Files/Google/Chrome/Application/chrome.exe",
  ["--headless=new", "--remote-debugging-port=9335", "--user-data-dir=" + process.env.TEMP + "/cdp-prof3", "--window-size=1366,900", "about:blank"], { stdio: "ignore" });
const sleep = ms => new Promise(r => setTimeout(r, ms));
let ver;
for (let i = 0; i < 50; i++) { try { ver = await (await fetch("http://127.0.0.1:9335/json/list")).json(); break; } catch { await sleep(200); } }
const ws = new WebSocket(ver.find(t => t.type === "page").webSocketDebuggerUrl);
await new Promise(r => ws.onopen = r);
let id = 0; const pending = {};
ws.onmessage = m => { const d = JSON.parse(m.data); if (d.id && pending[d.id]) { pending[d.id](d); delete pending[d.id]; } };
const send = (method, params = {}) => new Promise(r => { const i = ++id; pending[i] = r; ws.send(JSON.stringify({ id: i, method, params })); });
const ev = async expr => (await send("Runtime.evaluate", { expression: expr, returnByValue: true })).result.result.value;
await send("Page.enable");
await send("Page.navigate", { url: "http://127.0.0.1:8765" });
await sleep(5000);
const go = async p => { await ev(`document.querySelector('a[data-value="${p}"]').click()`); await sleep(2000); };
const vis = sel => ev(`Array.from(document.querySelectorAll('${sel}')).filter(e => e.offsetParent !== null).length`);
const ok = (name, cond, detail = "") => console.log(`${cond ? "OK  " : "FEJL"} ${name}${detail ? "  (" + detail + ")" : ""}`);

// To hændelser: tre rækker fra start, + giver fire, × på række 1 giver tre, resultatet følger med
await go("two");
const n0 = await vis("#two-facts .fact-row");
await ev(`document.getElementById("two-add").click()`); await sleep(1500);
const n1 = await vis("#two-facts .fact-row");
ok("To hændelser: + Tilføj oplysning", n0 === 3 && n1 === 4, `${n0} -> ${n1}`);
// Den nye række: vælg "uafhængige", så skal værdifeltet skjules
await ev(`(() => { const s = document.getElementById("two-type4"); s.value = "uafh"; s.dispatchEvent(new Event("change", { bubbles: true })); })()`); await sleep(1500);
ok("To hændelser: værdifeltet skjules ved 'uafhængige'", (await ev(`document.getElementById("two-v4").offsetParent === null`)) === true);
await ev(`document.getElementById("two-rm4").click()`); await sleep(1200);
await ev(`document.getElementById("two-rm3").click()`); await sleep(2000);
const n2 = await vis("#two-facts .fact-row");
const err = await ev(`(document.querySelector('.tab-pane.active .result-error') || {}).textContent || ""`);
ok("To hændelser: × fjerner rækker, og siden beder om en oplysning mere", n2 === 2 && /mangler en oplysning/.test(err), `${n2} rækker, "${err.slice(0, 60)}"`);

// Diskret variabel med given PMF: tilføj et spørgsmål, skriv i det, fjern det igen
await go("cdisc");
const a0 = await vis(".tab-pane.active .answer");
await ev(`document.getElementById("cdisc-qadd").click()`); await sleep(1500);
const q1 = await vis("#cdisc-questions .q-row");
await ev(`(() => { const i = document.getElementById("cdisc-qa1"); i.value = "x > 0"; i.dispatchEvent(new Event("input", { bubbles: true })); })()`); await sleep(2500);
const a1 = await vis(".tab-pane.active .answer");
ok("Given PMF: + Tilføj spørgsmål giver et svar mere", q1 === 1 && a1 === a0 + 1, `svar ${a0} -> ${a1}`);
await ev(`document.getElementById("cdisc-qrm1").click()`); await sleep(2500);
ok("Given PMF: × fjerner spørgsmålet og svaret", (await vis("#cdisc-questions .q-row")) === 0 && (await vis(".tab-pane.active .answer")) === a0);

// Simulering i to trin: felterne til Y's parametre vises, og resultatet regnes
await go("sim");
await ev(`document.querySelector('input[name="sim-mode"][value="two"]').click()`); await sleep(3500);
ok("Simulering i to trin: felter til Y givet X", (await vis("#sim-yparams input")) === 2 && (await vis(".tab-pane.active .answer")) > 0, `${await vis("#sim-yparams input")} felter`);

// Integraler: enkelt/dobbelt skifter felter, og plottet tegnes med skyderne
await go("integ");
ok("Integraler: dobbelt viser dy dx-grænserne", (await ev(`document.getElementById("integ-ylo").offsetParent !== null && document.getElementById("integ-g").offsetParent === null`)) === true);
await ev(`document.querySelector('input[name="integ-order"][value="dxdy"]').click()`); await sleep(2500);
ok("Integraler: dx dy skifter til de andre grænser", (await ev(`document.getElementById("integ-xlo").offsetParent !== null && document.getElementById("integ-ylo").offsetParent === null`)) === true);
await ev(`document.getElementById("integ-show_plot").click()`); await sleep(4000);
ok("Integraler: plottet tegnes", (await ev(`!!document.querySelector("#integ-plot img") && document.querySelector("#integ-plot img").naturalWidth > 100`)) === true);
await ev(`document.querySelector('input[name="integ-kind"][value="single"]').click()`); await sleep(2500);
ok("Integraler: enkelt viser f(x) og skjuler dobbelt-felterne", (await ev(`document.getElementById("integ-g").offsetParent !== null && document.getElementById("integ-xlo").offsetParent === null`)) === true);

// Lommeregner: differentiér viser "Antal gange"
await go("cas");
await ev(`document.querySelector('input[name="cas-mode"][value="diff"]').click()`); await sleep(2500);
ok("Lommeregner: Differentiér viser 'Antal gange'", (await ev(`document.getElementById("cas-n").offsetParent !== null && document.getElementById("cas-idx").offsetParent === null`)) === true);

// Total varians: felter til Y givet X
await go("totvar");
ok("Total varians: felter til Y givet X", (await vis("#totvar-yparams input")) === 2 && (await vis(".tab-pane.active .answer")) > 0);
chrome.kill(); process.exit(0);
