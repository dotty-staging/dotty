// Tokenizes a .magic file with the grammar and prints each token with its scopes.
// Usage: node scripts/tokenize.js <file> [fromLine[-toLine]]
// Lines are 1-based. Without a range, the whole file is printed.
const fs = require("fs");
const path = require("path");
const vsctm = require("vscode-textmate");
const oniguruma = require("vscode-oniguruma");

const [, , file, range] = process.argv;
if (!file) {
  console.error("usage: node scripts/tokenize.js <file> [fromLine[-toLine]]");
  process.exit(2);
}
let from = 1, to = Infinity;
if (range) {
  const [a, b] = range.split("-");
  from = Number(a); to = b ? Number(b) : from;
}

const wasmPath = require.resolve("vscode-oniguruma/release/onig.wasm");
const onigLib = oniguruma.loadWASM(fs.readFileSync(wasmPath).buffer).then(() => ({
  createOnigScanner: (s) => new oniguruma.OnigScanner(s),
  createOnigString: (s) => new oniguruma.OnigString(s),
}));

const grammarPath = path.join(__dirname, "..", "syntaxes", "magic.tmLanguage.json");
const registry = new vsctm.Registry({
  onigLib,
  loadGrammar: () => vsctm.parseRawGrammar(fs.readFileSync(grammarPath, "utf8"), grammarPath),
});

registry.loadGrammar("source.magic").then((grammar) => {
  const lines = fs.readFileSync(file, "utf8").split("\n");
  let ruleStack = vsctm.INITIAL;
  lines.forEach((line, i) => {
    const n = i + 1;
    const r = grammar.tokenizeLine(line, ruleStack);
    if (n >= from && n <= to) {
      console.log(`${n}: ${line}`);
      for (const t of r.tokens) {
        const text = line.slice(t.startIndex, t.endIndex);
        if (text.trim() === "") continue;
        // Drop the root scope; show the rest, innermost last.
        console.log(`    ${JSON.stringify(text).padEnd(28)} ${t.scopes.slice(1).join(" ")}`);
      }
    }
    ruleStack = r.ruleStack;
  });
});
