// Locate the puzzle grid with no assumptions about colour, resolution, or contrast.
//
// Real screenshots often have near-invisible internal cell separators (only ~1% darker than
// the paper) plus a bold outer frame. Per-line darkness thresholds can't see those separators.
// Instead we treat the grid as a PERIODIC signal: peel any outer frame, build a darkness
// profile along each axis, recover the cell pitch by autocorrelation, then lay down an evenly
// spaced comb of lines and keep the run with real support. This finds faint lines a threshold
// never could, while still working on bold, high-contrast grids.

open Pixels

type t = {
  rows: int,
  cols: int,
  xs: array<int>, // cols+1 vertical line positions (left→right)
  ys: array<int>, // rows+1 horizontal line positions (top→bottom)
}

// Paper = the dominant luminance of the grid's background. We take the mode over the CENTRAL
// region of the image only: the grid is centred, its cells are mostly empty paper, so the paper
// colour dominates there. Sampling the whole image would let an outer page margin or a dark
// surrounding background (e.g. a dark-mode screenshot) win the vote and poison every threshold.
let paperLuma = (p: Pixels.t): int => {
  // central half; fall back to the whole image if it is too small to sample.
  let x0 = p.width >= 8 ? p.width / 4 : 0
  let x1 = p.width >= 8 ? p.width * 3 / 4 : p.width
  let y0 = p.height >= 8 ? p.height / 4 : 0
  let y1 = p.height >= 8 ? p.height * 3 / 4 : p.height
  let hist = Belt.Array.make(256, 0)
  let step = 1 + (x1 - x0) * (y1 - y0) / 200000
  let y = ref(y0)
  while y.contents < y1 {
    let x = ref(x0)
    while x.contents < x1 {
      let l = luma(p.sample(x.contents, y.contents))
      Belt.Array.setExn(hist, l, Belt.Array.getExn(hist, l) + 1)
      x := x.contents + step
    }
    y := y.contents + step
  }
  let paper = ref(255)
  let peak = ref(-1)
  for l in 0 to 255 {
    if Belt.Array.getExn(hist, l) > peak.contents {
      peak := Belt.Array.getExn(hist, l)
      paper := l
    }
  }
  paper.contents
}

// Solid-ink threshold (for region borders and grid frame — NOT for faint grid lines).
let darkThreshold = (p: Pixels.t): int => paperLuma(p) * 6 / 10

// Clue-digit ink threshold. More lenient than `darkThreshold` so GREYED-OUT clue numbers
// (medium grey, well above the solid-ink cut) are still read. The clue strip holds only digits
// on paper — no grid lines (padded out by the caller) — so a near-paper cut is safe here.
let inkThreshold = (p: Pixels.t): int => paperLuma(p) * 82 / 100

let medianFloat = (xs: array<float>): float => {
  let s = Belt.SortArray.stableSortBy(xs, (a, b) => a -. b > 0.0 ? 1 : a == b ? 0 : -1)
  Belt.Array.getExn(s, Belt.Array.length(s) / 2)
}

// Recover the line positions along one axis over the rectangle [lo,hi) × [jLo, jLo+jLen).
// `vertical` selects whether we are finding vertical lines (scanning columns) or horizontal.
let axisLines = (p: Pixels.t, paper: int, lo: int, hi: int, jLo: int, jLen: int, vertical: bool): array<int> => {
  let nn = hi - lo
  if nn < 6 || jLen < 6 {
    []
  } else {
    // darkness profile: how much darker than paper each line is, averaged across the band.
    let prof = Belt.Array.makeBy(nn, i => {
      let s = ref(0)
      for jj in 0 to jLen - 1 {
        let c = vertical ? p.sample(lo + i, jLo + jj) : p.sample(jLo + jj, lo + i)
        let d = paper - luma(c)
        if d > 0 {
          s := s.contents + d
        }
      }
      Belt.Int.toFloat(s.contents) /. Belt.Int.toFloat(jLen)
    })

    // Subtract the baseline (the typical cell-column darkness) so paper jitter and blue fills
    // don't register — only real lines stand above zero. Without this, a fine comb scoops up
    // baseline noise and the capture metric below favours an absurdly small pitch.
    let baseline = medianFloat(prof)
    let prof = Belt.Array.map(prof, v => v -. baseline > 0.0 ? v -. baseline : 0.0)

    let pmax = {
      let m = nn / 3
      m > 200 ? 200 : m
    }
    let at = i => i >= 0 && i < nn ? Belt.Array.getExn(prof, i) : 0.0
    // Comb mass at pitch p (best phase); a 3-wide window per line catches thick lines.
    let combMass = p => {
      let best = ref(0.0)
      for off in 0 to p - 1 {
        let m = ref(0.0)
        let x = ref(off)
        while x.contents < nn {
          m := m.contents +. at(x.contents - 1) +. at(x.contents) +. at(x.contents + 1)
          x := x.contents + p
        }
        if m.contents > best.contents {
          best := m.contents
        }
      }
      best.contents
    }
    // Average darkness PER comb line — coverage-normalised, so a real period and its harmonic
    // score the same per line while a too-fine comb (extra empty lines) scores far lower.
    let perLine = p => combMass(p) *. Belt.Int.toFloat(p) /. Belt.Int.toFloat(nn)

    // Step 1: autocorrelation gives a period, but it may be a harmonic when thick region
    // borders dominate. Step 2: descend to the fundamental — replace p with p/2 or p/3 when
    // that finer comb keeps essentially the same per-line darkness (i.e. the in-between lines
    // are real). The per-line test is what makes this robust on tiny grids too.
    let mean = Belt.Array.reduce(prof, 0.0, (a, b) => a +. b) /. Belt.Int.toFloat(nn)
    let cen = Belt.Array.map(prof, v => v -. mean)
    let pMax = ref(8)
    let acMax = ref(-1.0e18)
    for pp in 8 to pmax {
      let s = ref(0.0)
      for i in 0 to nn - pp - 1 {
        s := s.contents +. Belt.Array.getExn(cen, i) *. Belt.Array.getExn(cen, i + pp)
      }
      if s.contents > acMax.contents {
        acMax := s.contents
        pMax := pp
      }
    }
    let pit = ref(pMax.contents)
    let cont = ref(true)
    while cont.contents {
      cont := false
      let base = pit.contents
      let cand = ref(base)
      for k in 2 to 3 {
        let pk = (base + k / 2) / k
        if pk >= 8 && pk < cand.contents && perLine(pk) >= 0.6 *. perLine(base) {
          cand := pk
        }
      }
      if cand.contents < base {
        pit := cand.contents
        cont := true
      }
    }
    let pit = pit.contents

    // phase: the comb offset whose lines sit on the darkest positions
    let phase = ref(0)
    let bestPh = ref(-1.0)
    for off in 0 to pit - 1 {
      let s = ref(0.0)
      let x = ref(off)
      while x.contents < nn {
        s := s.contents +. at(x.contents - 1) +. at(x.contents) +. at(x.contents + 1)
        x := x.contents + pit
      }
      if s.contents > bestPh.contents {
        bestPh := s.contents
        phase := off
      }
    }

    // comb positions, each with its local support (peak profile value nearby)
    let xs = []
    let sups = []
    let x = ref(mod(phase.contents, pit))
    while x.contents < nn {
      let s = ref(0.0)
      for d in -2 to 2 {
        let xi = x.contents + d
        if xi >= 0 && xi < nn && Belt.Array.getExn(prof, xi) > s.contents {
          s := Belt.Array.getExn(prof, xi)
        }
      }
      Belt.Array.push(xs, x.contents + lo)
      Belt.Array.push(sups, s.contents)
      x := x.contents + pit
    }

    // keep lines with real support; drop comb hits that land in blank margins
    let medSup = medianFloat(sups)
    let kept = []
    Belt.Array.forEachWithIndex(xs, (i, xv) =>
      if Belt.Array.getExn(sups, i) >= 0.5 *. medSup {
        Belt.Array.push(kept, xv)
      }
    )
    kept
  }
}

let detect = (p: Pixels.t): result<t, string> => {
  let paper = paperLuma(p)
  let solid = paper * 6 / 10
  let darkN = (x, y) => neutralDark(p.sample(x, y), solid)

  // Peel any solid outer frame (contiguous mostly-dark bands at the edges).
  let rowDark = y => {
    let c = ref(0)
    for x in 0 to p.width - 1 {
      if darkN(x, y) {
        c := c.contents + 1
      }
    }
    Belt.Int.toFloat(c.contents) /. Belt.Int.toFloat(p.width)
  }
  let colDark = x => {
    let c = ref(0)
    for y in 0 to p.height - 1 {
      if darkN(x, y) {
        c := c.contents + 1
      }
    }
    Belt.Int.toFloat(c.contents) /. Belt.Int.toFloat(p.height)
  }
  let t = ref(0)
  let b = ref(p.height)
  let l = ref(0)
  let r = ref(p.width)
  while t.contents < b.contents && rowDark(t.contents) > 0.5 {
    t := t.contents + 1
  }
  while b.contents > t.contents && rowDark(b.contents - 1) > 0.5 {
    b := b.contents - 1
  }
  while l.contents < r.contents && colDark(l.contents) > 0.5 {
    l := l.contents + 1
  }
  while r.contents > l.contents && colDark(r.contents - 1) > 0.5 {
    r := r.contents - 1
  }

  let xs = axisLines(p, paper, l.contents, r.contents, t.contents, b.contents - t.contents, true)
  let ys = axisLines(p, paper, t.contents, b.contents, l.contents, r.contents - l.contents, false)

  if Belt.Array.length(xs) < 2 || Belt.Array.length(ys) < 2 {
    Error(
      `Could not lock onto the grid. [paper ${Belt.Int.toString(paper)}; ` ++
      `lines found: ${Belt.Int.toString(Belt.Array.length(xs))} vertical, ${Belt.Int.toString(
          Belt.Array.length(ys),
        )} horizontal]`,
    )
  } else {
    Ok({rows: Belt.Array.length(ys) - 1, cols: Belt.Array.length(xs) - 1, xs, ys})
  }
}

// Centre point of cell (row, col).
let cellCenter = (g: t, row: int, col: int): (int, int) => {
  let x = (Belt.Array.getExn(g.xs, col) + Belt.Array.getExn(g.xs, col + 1)) / 2
  let y = (Belt.Array.getExn(g.ys, row) + Belt.Array.getExn(g.ys, row + 1)) / 2
  (x, y)
}
