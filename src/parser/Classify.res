// Decide each cell's state from its colours. Everything is relative (channel dominance,
// not fixed RGB values) so it survives theme/colour/brightness changes between screenshots.

open Pixels
open Puzzle

// Average colour and red/blue evidence over the central patch of a cell, ignoring the
// border lines near the edges.
type sample = {
  avg: rgb,
  redFrac: float, // fraction of clearly-red pixels (the cross mark)
  blueFrac: float, // fraction of clearly-blue pixels (the water fill)
}

let patch = (p: Pixels.t, x0: int, y0: int, x1: int, y1: int): sample => {
  let inset = (x1 - x0) / 4
  let inY = (y1 - y0) / 4
  let lx = x0 + inset
  let hx = x1 - inset
  let ly = y0 + inY
  let hy = y1 - inY
  let sumR = ref(0)
  let sumG = ref(0)
  let sumB = ref(0)
  let red = ref(0)
  let blue = ref(0)
  let n = ref(0)
  for y in ly to hy {
    for x in lx to hx {
      let c = p.sample(x, y)
      sumR := sumR.contents + c.r
      sumG := sumG.contents + c.g
      sumB := sumB.contents + c.b
      // Clearly red: red channel dominates both others by a margin.
      if c.r > c.g + 40 && c.r > c.b + 40 {
        red := red.contents + 1
      }
      // Clearly blue: blue dominates red and the pixel is not near-white.
      if c.b > c.r + 25 && c.b > c.g + 10 {
        blue := blue.contents + 1
      }
      n := n.contents + 1
    }
  }
  let cnt = n.contents == 0 ? 1 : n.contents
  {
    avg: {r: sumR.contents / cnt, g: sumG.contents / cnt, b: sumB.contents / cnt},
    redFrac: Belt.Int.toFloat(red.contents) /. Belt.Int.toFloat(cnt),
    blueFrac: Belt.Int.toFloat(blue.contents) /. Belt.Int.toFloat(cnt),
  }
}

let classifyCell = (p: Pixels.t, g: Grid.t, row: int, col: int): cellState => {
  let x0 = Belt.Array.getExn(g.xs, col)
  let x1 = Belt.Array.getExn(g.xs, col + 1)
  let y0 = Belt.Array.getExn(g.ys, row)
  let y1 = Belt.Array.getExn(g.ys, row + 1)
  let s = patch(p, x0, y0, x1, y1)
  // A cross is a red mark on otherwise empty paper; check it before water.
  if s.redFrac > 0.02 {
    Air
  } else if s.blueFrac > 0.25 {
    Water
  } else {
    Unknown
  }
}

let classifyBoard = (p: Pixels.t, g: Grid.t): board => {
  let b = Belt.Array.make(g.rows * g.cols, Unknown)
  for row in 0 to g.rows - 1 {
    for col in 0 to g.cols - 1 {
      Belt.Array.setExn(b, row * g.cols + col, classifyCell(p, g, row, col))
    }
  }
  b
}
