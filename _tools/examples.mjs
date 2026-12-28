// Typesets examples: runs each line of the list in yacas, and writes its input
// and its result as HTML.
//
//   npm install temml
//   node examples.mjs examples.txt yacas > ../_includes/examples.html
//   node examples.mjs next.txt yacas --rootdir ~/yacas/scripts > ../_includes/next.html
//
// "# Title" in the list begins a tab.
import { execFileSync } from "node:child_process";
import { readFileSync, writeFileSync, mkdtempSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import temml from "temml";

const [list, yacas, ...options] = process.argv.slice(2);
const escape = s => s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;")
  .replace(/{{/g, "{&#123;");  // not for Jekyll

function row(input, tex) {
  if (!tex.startsWith("$")) throw Error(`${input}: ${tex}`);
  tex = tex.slice(1, -1).trim();
  const result = /^[\d.]+$/.test(tex)
    ? `<span class="number">${tex}</span>`
    : temml.renderToString(tex, { displayMode: true });
  return `<div><dt><code>${escape(input)}</code></dt><dd>${result}</dd></div>\n`;
}

const lines = readFileSync(list, "utf8").split("\n").filter(Boolean);
const inputs = lines.filter(l => !l.startsWith("# "));
const script = join(mkdtempSync(join(tmpdir(), "yacas-")), "examples.ys");
writeFileSync(script, inputs.map(l => `WriteString(TeXForm(${l})); NewLine();`).join("\n"));
const results = execFileSync(yacas, [...options, script], { encoding: "utf8" }).split("\n");

const tabs = lines.filter(l => l.startsWith("# ")).map(l => l.slice(2));
let html = "", n = 0;
if (tabs.length) {
  html += `<div class="tabs" role="tablist" aria-label="Examples" hidden>\n${tabs.map((t, i) =>
    `<button role="tab" id="tab${i}" aria-controls="panel${i}">${t}</button>`).join("\n")}\n</div>\n`;
  tabs.forEach((title, i) => {
    const start = lines.indexOf("# " + title) + 1;
    let end = lines.findIndex((l, k) => k >= start && l.startsWith("# "));
    if (end < 0) end = lines.length;
    html += `<div id="panel${i}" role="tabpanel" aria-labelledby="tab${i}"><h3>${title}</h3>\n<dl class="session">\n`;
    for (const l of lines.slice(start, end)) html += row(l, results[n++]);
    html += "</dl></div>\n";
  });
} else {
  html = `<dl class="session">\n${inputs.map((l, i) => row(l, results[i])).join("")}</dl>\n`;
}
process.stdout.write(html);
