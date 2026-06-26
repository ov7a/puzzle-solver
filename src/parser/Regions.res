// Recover the aquarium regions. Thin lines are ordinary cell separators; thick lines are
// aquarium borders. We measure the ink between every pair of neighbouring cells and union
// the pairs separated only by a thin line. Thresholds are relative to the thinnest line seen.

open Pixels

// --- tiny union-find over cell indices ---
type uf = {parent: array<int>}
let makeUf = (n: int): uf => {parent: Belt.Array.makeBy(n, i => i)}
let rec find = (u: uf, i: int): int => {
  let p = Belt.Array.getExn(u.parent, i)
  if p == i {
    i
  } else {
    let root = find(u, p)
    Belt.Array.setExn(u.parent, i, root)
    root
  }
}
let union = (u: uf, a: int, b: int): unit =>
  Belt.Array.setExn(u.parent, find(u, a), find(u, b))

// Total dark ink in the thin band straddling the shared edge between two cells: we sum dark
// pixels ALONG the edge (length) AND across it (thickness). This separates an aquarium border
// from an ordinary separator in two independent ways — a thick line scores high via thickness
// (bold grids), a long solid line scores high via length (faint grids where only the border is
// inked) — so it works whether thin separators are drawn solidly or are nearly invisible.
let edgeInk = (p: Pixels.t, threshold: int, fixed: int, lo: int, hi: int, radius: int, vertical: bool): int => {
  let pad = (hi - lo) / 6 // skip the corners, where perpendicular lines always cross
  let cnt = ref(0)
  // Walk along the edge; at each step count it as inked if a dark pixel sits within `radius`
  // perpendicular of the comb line (the border may be a few px off the detected line centre).
  for v in lo + pad to hi - pad {
    for d in -radius to radius {
      let (x, y) = vertical ? (fixed + d, v) : (v, fixed + d)
      if x >= 0 && x < p.width && y >= 0 && y < p.height && neutralDark(p.sample(x, y), threshold) {
        cnt := cnt.contents + 1
      }
    }
  }
  cnt.contents
}

type boundary = {a: int, b: int, width: int}

let detect = (p: Pixels.t, g: Grid.t, _threshold: int): array<int> => {
  let cols = g.cols
  let id = (r, c) => r * cols + c
  let gx = i => Belt.Array.getExn(g.xs, i)
  let gy = i => Belt.Array.getExn(g.ys, i)
  // Aquarium borders are darker than the paper but NOT necessarily black — some are mid-grey,
  // while the thin cell separators sit just below paper. Use a threshold close to paper so grey
  // borders register; the bimodal split below still separates them from the lighter separators.
  let threshold = Grid.paperLuma(p) * 85 / 100
  // Perpendicular search radius: a border may sit a few px off the detected comb line.
  let pitch = gx(1) - gx(0)
  let radius = {
    let r = pitch / 6
    r < 2 ? 2 : r
  }

  let boundaries = []
  // Vertical boundaries between horizontally-adjacent cells: edge runs down rows.
  for r in 0 to g.rows - 1 {
    for c in 0 to cols - 2 {
      let w = edgeInk(p, threshold, gx(c + 1), gy(r), gy(r + 1), radius, true)
      Belt.Array.push(boundaries, {a: id(r, c), b: id(r, c + 1), width: w})
    }
  }
  // Horizontal boundaries between vertically-adjacent cells: edge runs across columns.
  for r in 0 to g.rows - 2 {
    for c in 0 to cols - 1 {
      let w = edgeInk(p, threshold, gy(r + 1), gx(c), gx(c + 1), radius, false)
      Belt.Array.push(boundaries, {a: id(r, c), b: id(r + 1, c), width: w})
    }
  }

  // Edge-ink values cluster: light separators near zero, then one or more bands of heavier
  // edges. Thin separators (faint or light-grey) carry far less ink than thick aquarium
  // borders. Peel off the lightest cluster by splitting at the FIRST significant gap scanning up
  // from the low end. With a single aquarium there is no significant gap and every pair unions.
  let sorted = Belt.SortArray.stableSortBy(Belt.Array.map(boundaries, x => x.width), (a, b) => a - b)
  let maxW = Belt.Array.getExn(sorted, Belt.Array.length(sorted) - 1)
  let thresh = {
    let t = maxW / 5
    t < 8 ? 8 : t
  }
  let cutoff = ref(maxW)
  let done = ref(false)
  let i = ref(1)
  while !done.contents && i.contents < Belt.Array.length(sorted) {
    let prev = Belt.Array.getExn(sorted, i.contents - 1)
    let cur = Belt.Array.getExn(sorted, i.contents)
    if cur - prev > thresh {
      cutoff := (prev + cur) / 2
      done := true
    }
    i := i.contents + 1
  }
  let cutoff = cutoff.contents

  let u = makeUf(g.rows * cols)
  Belt.Array.forEach(boundaries, bnd =>
    if bnd.width <= cutoff {
      union(u, bnd.a, bnd.b)
    }
  )

  // Renumber union-find roots into contiguous region ids 0..k-1.
  let labels = Belt.HashMap.Int.make(~hintSize=32)
  let next = ref(0)
  Belt.Array.makeBy(g.rows * cols, i => {
    let root = find(u, i)
    switch Belt.HashMap.Int.get(labels, root) {
    | Some(lbl) => lbl
    | None =>
      let lbl = next.contents
      Belt.HashMap.Int.set(labels, root, lbl)
      next := lbl + 1
      lbl
    }
  })
}
