// Sammenlign to kørsler af tjek_sider.mjs: teksten på hver side og hvilke felter der er synlige.
// Brug: node tools/sammenlign_sider.mjs foer.json efter.json. Kør tjek_sider.mjs før og efter en ændring i mod_*.R.
import fs from "node:fs";
const [a, b] = process.argv.slice(2).map(f => JSON.parse(fs.readFileSync(f, "utf8")));
let diffs = 0;
for (const pa of a) {
  const pb = b.find(p => p.page === pa.page);
  if (!pb) { console.log(`${pa.page}: mangler`); diffs++; continue; }
  const visA = pa.panels.map(s => s.split(" => ").pop()).join(""), visB = pb.panels.map(s => s.split(" => ").pop()).join("");
  const probs = [];
  if (pa.text !== pb.text) {
    const la = pa.text.split("\n"), lb = pb.text.split("\n");
    const i = la.findIndex((l, k) => l !== lb[k]);
    probs.push(`tekst afviger ved linje ${i}: "${(la[i] || "").slice(0, 90)}" -> "${(lb[i] || "").slice(0, 90)}"`);
  }
  if (visA !== visB) probs.push(`synlige paneler afviger (${pa.panels.length} -> ${pb.panels.length})`);
  if (pa.inputs !== pb.inputs) probs.push(`antal synlige felter ${pa.inputs} -> ${pb.inputs}`);
  if (pa.answers !== pb.answers) probs.push(`antal svar ${pa.answers} -> ${pb.answers}`);
  if (probs.length) { diffs++; console.log(`${pa.page}: ${probs.join("; ")}`); }
}
console.log(`${a.length} sider sammenlignet, ${diffs} afviger`);
