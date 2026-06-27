// Deterministic clue-digit reader: crop the ink in a clue cell, split it into single digits,
// normalise each to a fixed bitmap, and pick the closest of ten reference bitmaps. The
// reference set is injected (the UI renders 0–9 in the platform font), so this module stays
// pure and font-agnostic. Low scores are reported so the UI can flag them for manual fixing.

open Pixels

let normW = 12
let normH = 18

type bitmap = {w: int, h: int, on: array<bool>}
type box = {x0: int, y0: int, x1: int, y1: int}
type template = {value: int, glyph: bitmap}

let isDark = (p: Pixels.t, threshold: int, x: int, y: int): bool =>
  x >= 0 && x < p.width && y >= 0 && y < p.height && luma(p.sample(x, y)) < threshold

// Tight bounding box of dark ink inside `b`, or None if the region is blank.
let inkBBox = (p: Pixels.t, threshold: int, b: box): option<box> => {
  let minX = ref(b.x1)
  let maxX = ref(b.x0)
  let minY = ref(b.y1)
  let maxY = ref(b.y0)
  let found = ref(false)
  for y in b.y0 to b.y1 - 1 {
    for x in b.x0 to b.x1 - 1 {
      if isDark(p, threshold, x, y) {
        found := true
        if x < minX.contents { minX := x }
        if x > maxX.contents { maxX := x }
        if y < minY.contents { minY := y }
        if y > maxY.contents { maxY := y }
      }
    }
  }
  found.contents ? Some({x0: minX.contents, y0: minY.contents, x1: maxX.contents + 1, y1: maxY.contents + 1}) : None
}

// Split a multi-digit clue into single-digit boxes by vertical gaps of blank columns.
let segment = (p: Pixels.t, threshold: int, b: box): array<box> => {
  switch inkBBox(p, threshold, b) {
  | None => []
  | Some(bb) =>
    let colInk = Belt.Array.makeBy(bb.x1 - bb.x0, dx => {
      let x = bb.x0 + dx
      let has = ref(false)
      for y in bb.y0 to bb.y1 - 1 {
        if isDark(p, threshold, x, y) { has := true }
      }
      has.contents
    })
    let segs = []
    let start = ref(-1)
    Belt.Array.forEachWithIndex(colInk, (dx, ink) => {
      if ink && start.contents < 0 {
        start := dx
      } else if !ink && start.contents >= 0 {
        Belt.Array.push(segs, {x0: bb.x0 + start.contents, y0: bb.y0, x1: bb.x0 + dx, y1: bb.y1})
        start := -1
      }
    })
    if start.contents >= 0 {
      Belt.Array.push(segs, {x0: bb.x0 + start.contents, y0: bb.y0, x1: bb.x1, y1: bb.y1})
    }
    segs
  }
}

// Resample the ink in `b` into a fixed normW×normH binary bitmap.
let normalize = (p: Pixels.t, threshold: int, b: box): bitmap => {
  let w = b.x1 - b.x0
  let h = b.y1 - b.y0
  let on = Belt.Array.make(normW * normH, false)
  for ty in 0 to normH - 1 {
    for tx in 0 to normW - 1 {
      let sx0 = b.x0 + tx * w / normW
      let sx1 = b.x0 + (tx + 1) * w / normW
      let sy0 = b.y0 + ty * h / normH
      let sy1 = b.y0 + (ty + 1) * h / normH
      let dark = ref(0)
      let total = ref(0)
      for sy in sy0 to (sy1 > sy0 ? sy1 - 1 : sy0) {
        for sx in sx0 to (sx1 > sx0 ? sx1 - 1 : sx0) {
          total := total.contents + 1
          if isDark(p, threshold, sx, sy) { dark := dark.contents + 1 }
        }
      }
      let frac = Belt.Int.toFloat(dark.contents) /. Belt.Int.toFloat(total.contents == 0 ? 1 : total.contents)
      Belt.Array.setExn(on, ty * normW + tx, frac >= 0.35)
    }
  }
  {w: normW, h: normH, on}
}

// Fraction of matching pixels between two same-sized bitmaps.
let similarity = (a: bitmap, b: bitmap): float => {
  let n = Belt.Array.length(a.on)
  let same = ref(0)
  for i in 0 to n - 1 {
    if Belt.Array.getExn(a.on, i) == Belt.Array.getExn(b.on, i) {
      same := same.contents + 1
    }
  }
  Belt.Int.toFloat(same.contents) /. Belt.Int.toFloat(n)
}

let matchGlyph = (glyph: bitmap, templates: array<template>): (int, float) => {
  let bestVal = ref(0)
  let bestScore = ref(-1.0)
  Belt.Array.forEach(templates, t => {
    let s = similarity(glyph, t.glyph)
    if s > bestScore.contents {
      bestScore := s
      bestVal := t.value
    }
  })
  (bestVal.contents, bestScore.contents)
}

// Darkest and lightest luma inside a clue box. The lightest is the local paper; the darkest is
// the clue ink (whatever its shade). Used to pick an ink cut adapted to THIS cell.
let lumaRange = (p: Pixels.t, b: box): (int, int) => {
  let mn = ref(255)
  let mx = ref(0)
  for y in b.y0 to b.y1 - 1 {
    for x in b.x0 to b.x1 - 1 {
      if x >= 0 && x < p.width && y >= 0 && y < p.height {
        let l = luma(p.sample(x, y))
        if l < mn.contents { mn := l }
        if l > mx.contents { mx := l }
      }
    }
  }
  (mn.contents, mx.contents)
}

// Per-cell ink cut: midway between the local paper and the darkest ink. This reads BLACK and
// GREYED-OUT clues alike — a grey digit (well above any fixed solid-ink cut) still sits far below
// its own cell's paper, so a relative midpoint catches it. `fallback` (the global lenient cut)
// is used only when the cell has too little contrast to trust (effectively blank).
let cellThreshold = (p: Pixels.t, b: box, fallback: int): int => {
  let (mn, mx) = lumaRange(p, b)
  // Require real ink: a blank cell has near-uniform luma. Demand the darkest pixel be clearly
  // below the local paper before we believe there's a digit here.
  if mx - mn < 30 {
    fallback
  } else {
    mn + (mx - mn) * 55 / 100
  }
}

// Read the whole multi-digit number in a clue cell. Returns the value and the worst
// per-digit match score (the confidence the UI uses to decide whether to flag it).
let recognizeNumber = (p: Pixels.t, fallback: int, b: box, templates: array<template>): option<(int, float)> => {
  let threshold = cellThreshold(p, b, fallback)
  let segs = segment(p, threshold, b)
  if Belt.Array.length(segs) == 0 || Belt.Array.length(templates) == 0 {
    None
  } else {
    let value = ref(0)
    let worst = ref(1.0)
    Belt.Array.forEach(segs, seg => {
      let (digit, score) = matchGlyph(normalize(p, threshold, seg), templates)
      value := value.contents * 10 + digit
      if score < worst.contents { worst := score }
    })
    Some((value.contents, worst.contents))
  }
}
