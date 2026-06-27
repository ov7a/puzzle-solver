// Real-screenshot regression test: decode the parse*.png fixtures (puzzle-aquarium.com captures)
// and assert the parser reads their clues. PNGs are decoded WITHOUT ImageMagick/pngjs — via the
// browser/runtime DecompressionStream (which bun provides), the same path the app uses under
// Firefox anti-fingerprinting. Templates come from BakedGlyphs (the real-font set baked from these
// screenshots), so this exercises the full pixels → clues pipeline end to end.
import { readFileSync } from "node:fs";
import * as Pixels from "../lib/es6/src/parser/Pixels.res.js";
import * as Parser from "../lib/es6/src/parser/Parser.res.js";
import * as BakedGlyphs from "../lib/es6/src/parser/BakedGlyphs.res.js";
import * as Solver from "../lib/es6/src/solver/Solver.res.js";
import * as Puzzle from "../lib/es6/src/solver/Puzzle.res.js";

let failed = 0;
const check = (name, cond) => {
  console.log((cond ? "  ok   " : "  FAIL ") + name);
  if (!cond) failed++;
};

async function inflate(comp) {
  const stream = new Blob([comp]).stream().pipeThrough(new DecompressionStream("deflate"));
  return new Uint8Array(await new Response(stream).arrayBuffer());
}

// Minimal PNG decoder (8-bit, non-interlaced; colour types 0/2/4/6) → flat RGBA int array.
async function decodePng(bytes) {
  let pos = 8, w, h, bd, ct, il;
  const idat = [];
  const u32 = (i) => (bytes[i] << 24 | bytes[i + 1] << 16 | bytes[i + 2] << 8 | bytes[i + 3]) >>> 0;
  while (pos < bytes.length) {
    const len = u32(pos);
    const t = String.fromCharCode(bytes[pos + 4], bytes[pos + 5], bytes[pos + 6], bytes[pos + 7]);
    const d = pos + 8;
    if (t === "IHDR") { w = u32(d); h = u32(d + 4); bd = bytes[d + 8]; ct = bytes[d + 9]; il = bytes[d + 12]; }
    else if (t === "IDAT") idat.push(bytes.slice(d, d + len));
    else if (t === "IEND") break;
    pos = d + len + 4;
  }
  if (bd !== 8 || il !== 0) throw new Error("unsupported PNG (bitDepth/interlace)");
  let total = 0; idat.forEach((a) => (total += a.length));
  const comp = new Uint8Array(total); let off = 0;
  idat.forEach((a) => { comp.set(a, off); off += a.length; });
  const raw = await inflate(comp);
  const ch = ct === 6 ? 4 : ct === 2 ? 3 : ct === 4 ? 2 : 1;
  const bpp = Math.max(1, Math.ceil((ch * bd) / 8));
  const stride = Math.ceil((ch * bd * w) / 8);
  const out = new Array(w * h * 4);
  let prev = new Uint8Array(stride), p = 0;
  for (let y = 0; y < h; y++) {
    const f = raw[p++]; const cur = new Uint8Array(stride);
    for (let x = 0; x < stride; x++) {
      const a = x >= bpp ? cur[x - bpp] : 0, b = prev[x], c = x >= bpp ? prev[x - bpp] : 0, v = raw[p + x];
      let val;
      if (f === 0) val = v; else if (f === 1) val = v + a; else if (f === 2) val = v + b;
      else if (f === 3) val = v + ((a + b) >> 1);
      else if (f === 4) { const q = a + b - c, pa = Math.abs(q - a), pb = Math.abs(q - b), pc = Math.abs(q - c); val = v + (pa <= pb && pa <= pc ? a : pb <= pc ? b : c); }
      else val = v;
      cur[x] = val & 255;
    }
    p += stride;
    for (let x = 0; x < w; x++) {
      const o = (y * w + x) * 4;
      if (ct === 6) { out[o] = cur[x * 4]; out[o + 1] = cur[x * 4 + 1]; out[o + 2] = cur[x * 4 + 2]; out[o + 3] = cur[x * 4 + 3]; }
      else if (ct === 2) { out[o] = cur[x * 3]; out[o + 1] = cur[x * 3 + 1]; out[o + 2] = cur[x * 3 + 2]; out[o + 3] = 255; }
      else if (ct === 0) { const g = cur[x]; out[o] = g; out[o + 1] = g; out[o + 2] = g; out[o + 3] = 255; }
      else { const g = cur[x * 2]; out[o] = g; out[o + 1] = g; out[o + 2] = g; out[o + 3] = cur[x * 2 + 1]; }
    }
    prev = cur;
  }
  return [w, h, out];
}

const templates = BakedGlyphs.templates();
// parse1..6 are the same puzzle in different colours/crops; parse7 is a 15x15 puzzle.
const A = { cols: [3, 5, 3, 6, 5, 5, 5, 7, 6, 7], rows: [7, 6, 3, 6, 5, 6, 4, 3, 4, 8] };
const cases = {
  parse1: A, parse2: A, parse3: A, parse4: A, parse5: A, parse6: A,
  parse7: { cols: [4, 9, 8, 7, 5, 5, 2, 7, 7, 9, 10, 7, 5, 3, 4], rows: [12, 9, 5, 4, 7, 9, 9, 5, 2, 4, 5, 1, 12, 5, 3] },
};

const dir = new URL("./fixtures/", import.meta.url);
for (const [name, exp] of Object.entries(cases)) {
  const [w, h, data] = await decodePng(new Uint8Array(readFileSync(new URL(name + ".png", dir))));
  const res = Parser.parse(Pixels.fromBytes(w, h, data), templates);
  if (res.TAG === "Error") { check(name + ": parsed (" + res._0 + ")", false); continue; }
  const p = res._0.puzzle;
  check(name + ": column clues", p.colClues.join(",") === exp.cols.join(","));
  check(name + ": row clues", p.rowClues.join(",") === exp.rows.join(","));
}

// Regression: an OVERFLOW look-ahead ("…more than its clue") must not narrate the air-up gravity
// step ("Water can't sit above an empty cell…"). That step forces only empties, so it can't drive
// an overflow — it's a confusing side-branch. Solve parse7 and confirm none slip through.
{
  const [w, h, data] = await decodePng(new Uint8Array(readFileSync(new URL("parse7.png", dir))));
  const res = Parser.parse(Pixels.fromBytes(w, h, data), templates);
  const p = res._0.puzzle;
  const b = Puzzle.copy(res._0.board);
  let spurious = 0;
  for (let s = 0; s < 400; s++) {
    const d = Solver.nextStep(p, b);
    if (!d) break;
    if (d.rule === "Look-ahead" && d.explanation.includes("more than its clue") && d.explanation.includes("sit above an empty cell")) {
      spurious++;
    }
    Solver.applyChanges(b, p, d.changes);
  }
  check("parse7: overflow look-aheads omit the irrelevant air-up step", spurious === 0);
}

if (failed > 0) {
  console.log(`\n${failed} image-clue check(s) FAILED`);
  process.exit(1);
}
console.log("All image-clue tests passed.");
