// A pure, backend-agnostic view of an image. The UI builds one of these from a canvas's
// ImageData; tests build one from a synthetic byte array. Nothing here touches the DOM.

type rgb = {r: int, g: int, b: int}

type t = {
  width: int,
  height: int,
  sample: (int, int) => rgb,
}

let luma = (c: rgb): int => (c.r * 299 + c.g * 587 + c.b * 114) / 1000

// Colour saturation in [0,1]. Grid lines are neutral (≈0); coloured fills are high.
let saturation = (c: rgb): float => {
  let mx = c.r > c.g ? (c.r > c.b ? c.r : c.b) : c.g > c.b ? c.g : c.b
  let mn = c.r < c.g ? (c.r < c.b ? c.r : c.b) : c.g < c.b ? c.g : c.b
  mx == 0 ? 0.0 : Belt.Int.toFloat(mx - mn) /. Belt.Int.toFloat(mx)
}

// "Ink": dark AND neutral, so coloured water/cross fills are not mistaken for grid lines.
let neutralDark = (c: rgb, threshold: int): bool => luma(c) < threshold && saturation(c) < 0.3

// Build from a flat RGBA byte array (row-major), as produced by canvas getImageData.
let fromBytes = (width: int, height: int, data: array<int>): t => {
  width,
  height,
  sample: (x, y) => {
    let i = (y * width + x) * 4
    {
      r: Belt.Array.getExn(data, i),
      g: Belt.Array.getExn(data, i + 1),
      b: Belt.Array.getExn(data, i + 2),
    }
  },
}
