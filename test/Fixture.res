// Shared test helper: render a puzzle (regions, fills, clues) into a synthetic RGBA image,
// and build digit-match templates the same way the UI does. Used by the parser tests so we
// can exercise the full pixels→puzzle pipeline deterministically, with no PNG decoding.

// 3x5 glyph patterns for digits 0-9 (column-major reading: row*3 + col).
let patterns = [
  "111101101101111",
  "010110010010111",
  "111001111100111",
  "111001111001111",
  "101101111001001",
  "111100111001111",
  "111100111101111",
  "111001010010010",
  "111101111101111",
  "111101111001111",
]

let drawDigit = (setter: (int, int) => unit, ox: int, oy: int, scale: int, d: int): unit => {
  let pat = Belt.Array.getExn(patterns, d)
  for py in 0 to 4 {
    for px in 0 to 2 {
      if Js.String.charAt(py * 3 + px, pat) == "1" {
        for yy in 0 to scale - 1 {
          for xx in 0 to scale - 1 {
            setter(ox + px * scale + xx, oy + py * scale + yy)
          }
        }
      }
    }
  }
}

let digitsOf = (value: int): array<int> => {
  let s = Belt.Int.toString(value)
  Belt.Array.makeBy(Js.String.length(s), i =>
    Belt.Option.getExn(Belt.Int.fromString(Js.String.charAt(i, s)))
  )
}

let numberWidth = (value: int, scale: int): int => {
  let len = Belt.Array.length(digitsOf(value))
  len * 3 * scale + (len - 1) * scale
}

// Draw a (possibly multi-digit) number, leaving a blank column between digits so the parser
// can segment them.
let drawNumber = (setter, ox, oy, scale, value): unit =>
  Belt.Array.forEachWithIndex(digitsOf(value), (i, d) =>
    drawDigit(setter, ox + i * (3 * scale + scale), oy, scale, d)
  )

type image = {width: int, height: int, data: array<int>}

let makeImage = (
  ~regions: array<string>,
  ~fills: array<string>,
  ~rowClues: array<int>,
  ~colClues: array<int>,
  ~cell: int,
  ~off: int,
  ~bg: (int, int, int)=(255, 255, 255),
  ~frame: option<(int, (int, int, int))>=?,
  ~margin: int=4,
  ~thinColor: (int, int, int)=(0, 0, 0),
  // Clue indices to render in grey instead of black (mimics "greyed-out" clues on real sites).
  ~greyCols: array<int>=[],
  ~greyRows: array<int>=[],
  ~greyColor: (int, int, int)=(175, 175, 175),
): image => {
  let n = Belt.Array.length(regions)
  let cols = Js.String.length(Belt.Array.getExn(regions, 0))
  let w = off + cols * cell + margin
  let h = off + n * cell + margin
  let buf = Belt.Array.make(w * h * 4, 255)
  let setPx = (x, y, r, g, b) =>
    if x >= 0 && x < w && y >= 0 && y < h {
      let i = (y * w + x) * 4
      Belt.Array.setExn(buf, i, r)
      Belt.Array.setExn(buf, i + 1, g)
      Belt.Array.setExn(buf, i + 2, b)
    }
  let fillRect = (x0, y0, x1, y1, r, g, b) =>
    for y in y0 to y1 - 1 {
      for x in x0 to x1 - 1 {
        setPx(x, y, r, g, b)
      }
    }
  // background fill (paper colour)
  let (br, bgc, bb) = bg
  fillRect(0, 0, w, h, br, bgc, bb)
  // optional dark outer frame around the whole image
  switch frame {
  | Some((t, (fr, fg, fb))) =>
    fillRect(0, 0, w, t, fr, fg, fb)
    fillRect(0, h - t, w, h, fr, fg, fb)
    fillRect(0, 0, t, h, fr, fg, fb)
    fillRect(w - t, 0, w, h, fr, fg, fb)
  | None => ()
  }
  let gx = i => off + i * cell
  let gy = i => off + i * cell
  let regionAt = (r, c) => Js.String.charAt(c, Belt.Array.getExn(regions, r))

  // cell fills
  for r in 0 to n - 1 {
    for c in 0 to cols - 1 {
      let f = Js.String.charAt(c, Belt.Array.getExn(fills, r))
      let x0 = gx(c)
      let y0 = gy(r)
      if f == "W" {
        fillRect(x0 + 2, y0 + 2, x0 + cell - 2, y0 + cell - 2, 150, 200, 255)
      } else if f == "X" {
        for t in 0 to 16 {
          setPx(x0 + 12 + t, y0 + 12 + t, 230, 30, 30)
          setPx(x0 + 28 - t, y0 + 12 + t, 230, 30, 30)
        }
      }
    }
  }

  // grid lines: thick black where regions differ, thin (optionally grey) within an aquarium
  let (tr, tg, tb) = thinColor
  let vSeg = (x, y0, y1, thick, dark) =>
    dark
      ? fillRect(x - thick / 2, y0, x - thick / 2 + thick, y1, 0, 0, 0)
      : fillRect(x - thick / 2, y0, x - thick / 2 + thick, y1, tr, tg, tb)
  let hSeg = (y, x0, x1, thick, dark) =>
    dark
      ? fillRect(x0, y - thick / 2, x1, y - thick / 2 + thick, 0, 0, 0)
      : fillRect(x0, y - thick / 2, x1, y - thick / 2 + thick, tr, tg, tb)
  for r in 0 to n - 1 {
    for c in 0 to cols - 1 {
      if c < cols - 1 {
        let thick = regionAt(r, c) != regionAt(r, c + 1)
        vSeg(gx(c + 1), gy(r), gy(r + 1), thick ? 3 : 1, thick)
      }
      if r < n - 1 {
        let thick = regionAt(r, c) != regionAt(r + 1, c)
        hSeg(gy(r + 1), gx(c), gx(c + 1), thick ? 3 : 1, thick)
      }
    }
  }
  vSeg(gx(0), gy(0), gy(n), 3, true)
  vSeg(gx(cols), gy(0), gy(n), 3, true)
  hSeg(gy(0), gx(0), gx(cols), 3, true)
  hSeg(gy(n), gx(0), gx(cols), 3, true)

  // clue digits
  let black = (x, y) => setPx(x, y, 0, 0, 0)
  let (gyr, gyg, gyb) = greyColor
  let grey = (x, y) => setPx(x, y, gyr, gyg, gyb)
  let scale = 4
  let gh = 5 * scale
  // Clues live in the one-cell strip right next to the grid (as on real puzzle sites).
  for c in 0 to cols - 1 {
    let v = Belt.Array.getExn(colClues, c)
    let ink = Belt.Array.some(greyCols, i => i == c) ? grey : black
    drawNumber(ink, gx(c) + (cell - numberWidth(v, scale)) / 2, off - cell + (cell - gh) / 2, scale, v)
  }
  for r in 0 to n - 1 {
    let v = Belt.Array.getExn(rowClues, r)
    let ink = Belt.Array.some(greyRows, i => i == r) ? grey : black
    drawNumber(ink, off - cell + (cell - numberWidth(v, scale)) / 2, gy(r) + (cell - gh) / 2, scale, v)
  }

  {width: w, height: h, data: buf}
}

// Build digit templates exactly as the UI does (render a glyph, normalise it).
let templates = (): array<Digits.template> => {
  Belt.Array.makeBy(10, d => {
    let tw = 40
    let th = 50
    let tbuf = Belt.Array.make(tw * th * 4, 255)
    let setter = (x, y) =>
      if x >= 0 && x < tw && y >= 0 && y < th {
        let i = (y * tw + x) * 4
        Belt.Array.setExn(tbuf, i, 0)
        Belt.Array.setExn(tbuf, i + 1, 0)
        Belt.Array.setExn(tbuf, i + 2, 0)
      }
    drawDigit(setter, 8, 8, 6, d)
    let tp = Pixels.fromBytes(tw, th, tbuf)
    let segs = Digits.segment(tp, 128, {x0: 0, y0: 0, x1: tw, y1: th})
    {Digits.value: d, glyph: Digits.normalize(tp, 128, Belt.Array.getExn(segs, 0))}
  })
}
