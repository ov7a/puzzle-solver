// Headless parser tests over synthetic images built by Fixture. We assert the full
// pixels→puzzle pipeline: grid detection, cell classification, aquarium regions and clues.

exception TestFailed(string)
let check = (name: string, cond: bool): unit => {
  Js.log((cond ? "  ok   " : "  FAIL ") ++ name)
  if !cond {
    raise(TestFailed(name))
  }
}

let templates = Fixture.templates()

// Region-partition equivalence: ids may be numbered differently, so compare "same region?"
// for every pair of cells against the expected ASCII map.
let partitionMatches = (regions: array<string>, cols: int, reg: array<int>): bool => {
  let charAt = i => Js.String.charAt(mod(i, cols), Belt.Array.getExn(regions, i / cols))
  let ok = ref(true)
  let total = Belt.Array.length(reg)
  for i in 0 to total - 1 {
    for j in 0 to total - 1 {
      let same = Belt.Array.getExn(reg, i) == Belt.Array.getExn(reg, j)
      if same != (charAt(i) == charAt(j)) {
        ok := false
      }
    }
  }
  ok.contents
}

let boardOf = (fills: array<string>, cols: int): Puzzle.board => {
  let n = Belt.Array.length(fills)
  Belt.Array.makeBy(n * cols, k =>
    Js.String.charAt(mod(k, cols), Belt.Array.getExn(fills, k / cols)) == "W"
      ? Puzzle.Water
      : Puzzle.Air
  )
}

let runCase = (~name, ~regions, ~fills, ~rowClues, ~colClues, ~bg=(255, 255, 255), ~frame=?, ~cell=40, ~off=44, ~margin=4, ~greyCols=[], ~greyRows=[]) => {
  let cols = Js.String.length(Belt.Array.getExn(regions, 0))
  let img = Fixture.makeImage(~regions, ~fills, ~rowClues, ~colClues, ~cell, ~off, ~margin, ~bg, ~frame=?frame, ~greyCols, ~greyRows)
  let px = Pixels.fromBytes(img.width, img.height, img.data)
  switch Parser.parse(px, templates) {
  | Error(msg) => check(name ++ ": parsed (" ++ msg ++ ")", false)
  | Ok(p) =>
    check(
      name ++ ": grid " ++ Belt.Int.toString(Belt.Array.length(regions)) ++ "x" ++ Belt.Int.toString(cols),
      p.puzzle.rows == Belt.Array.length(regions) && p.puzzle.cols == cols,
    )
    check(name ++ ": cell states", p.board == boardOf(fills, cols))
    check(name ++ ": aquarium regions", partitionMatches(regions, cols, p.puzzle.regionOf))
    check(name ++ ": row clues", p.puzzle.rowClues == rowClues)
    check(name ++ ": col clues", p.puzzle.colClues == colClues)
  }
}

// ---- small 3x3 -----------------------------------------------------------------
runCase(
  ~name="3x3",
  ~regions=["AAB", "ABB", "CCB"],
  ~fills=["XXX", "WWW", "WWW"],
  ~rowClues=[0, 3, 3],
  ~colClues=[2, 2, 2],
)

// ---- real-scale 10x10 with two-digit ("10") clues ------------------------------
// Ten rectangular aquariums; each given a water level, then clues derived from the
// resulting fully-decided solution. Exercises segmentation of two-digit clues.
runCase(
  ~name="10x10",
  ~regions=[
    "AAAAABBBBB",
    "AAAAABBBBB",
    "CCCDDDDEEE",
    "CCCDDDDEEE",
    "CCCDDDDEEE",
    "FFFFFGGGGG",
    "FFFFFGGGGG",
    "HHHIIIIJJJ",
    "HHHIIIIJJJ",
    "HHHIIIIJJJ",
  ],
  ~fills=[
    "XXXXXXXXXX",
    "WWWWWXXXXX",
    "XXXXXXXWWW",
    "WWWXXXXWWW",
    "WWWWWWWWWW",
    "XXXXXWWWWW",
    "WWWWWWWWWW",
    "XXXXXXXWWW",
    "WWWXXXXWWW",
    "WWWWWWWWWW",
  ],
  ~rowClues=[0, 5, 3, 6, 10, 5, 10, 3, 6, 10],
  ~colClues=[6, 6, 6, 4, 4, 4, 4, 8, 8, 8],
)

// ---- real-screenshot conditions: beige paper + dark outer frame ---------------
// Same puzzle as the 10x10 case, but rendered like puzzle-aquarium.com: non-white paper
// and a near-black frame around everything. Guards the paper-relative threshold and the
// even-spacing line filter that ignores the frame.
runCase(
  ~name="10x10 beige+frame",
  ~regions=[
    "AAAAABBBBB",
    "AAAAABBBBB",
    "CCCDDDDEEE",
    "CCCDDDDEEE",
    "CCCDDDDEEE",
    "FFFFFGGGGG",
    "FFFFFGGGGG",
    "HHHIIIIJJJ",
    "HHHIIIIJJJ",
    "HHHIIIIJJJ",
  ],
  ~fills=[
    "XXXXXXXXXX",
    "WWWWWXXXXX",
    "XXXXXXXWWW",
    "WWWXXXXWWW",
    "WWWWWWWWWW",
    "XXXXXWWWWW",
    "WWWWWWWWWW",
    "XXXXXXXWWW",
    "WWWXXXXWWW",
    "WWWWWWWWWW",
  ],
  ~rowClues=[0, 5, 3, 6, 10, 5, 10, 3, 6, 10],
  ~colClues=[6, 6, 6, 4, 4, 4, 4, 8, 8, 8],
  ~cell=48,
  ~off=96,
  ~margin=96,
  ~bg=(242, 231, 195),
  ~frame=(16, (24, 24, 24)),
)

// ---- greyed-out clues -----------------------------------------------------------
// Real sites grey out clues the user has "satisfied". Those digits sit well above the
// solid-ink cut, so the lenient clue-ink threshold must still read them. Half the clues here
// are grey; all must come back identical to a fully-black rendering.
runCase(
  ~name="greyed clues",
  ~regions=["AAB", "ABB", "CCB"],
  ~fills=["XXX", "WWW", "WWW"],
  ~rowClues=[0, 3, 3],
  ~colClues=[2, 2, 2],
  ~greyCols=[0, 2],
  ~greyRows=[1],
)

// ---- dark surrounding background + beige paper + greyed clues (dark-mode screenshot) -------
// A thick near-black frame surrounds a beige card. Over the WHOLE image the dark border is the
// dominant luminance, which would poison every paper-relative threshold — so paper must be the
// dominant colour of the CENTRAL region instead. Combined with greyed clues, this is the
// hardest of the real fixtures (parse6).
runCase(
  ~name="dark surround + beige + greyed",
  ~regions=[
    "AAAAABBBBB",
    "AAAAABBBBB",
    "CCCDDDDEEE",
    "CCCDDDDEEE",
    "CCCDDDDEEE",
    "FFFFFGGGGG",
    "FFFFFGGGGG",
    "HHHIIIIJJJ",
    "HHHIIIIJJJ",
    "HHHIIIIJJJ",
  ],
  ~fills=[
    "XXXXXXXXXX",
    "WWWWWXXXXX",
    "XXXXXXXWWW",
    "WWWXXXXWWW",
    "WWWWWWWWWW",
    "XXXXXWWWWW",
    "WWWWWWWWWW",
    "XXXXXXXWWW",
    "WWWXXXXWWW",
    "WWWWWWWWWW",
  ],
  ~rowClues=[0, 5, 3, 6, 10, 5, 10, 3, 6, 10],
  ~colClues=[6, 6, 6, 4, 4, 4, 4, 8, 8, 8],
  ~cell=40,
  ~off=240,
  ~margin=240,
  ~bg=(242, 231, 195),
  ~frame=(190, (24, 24, 24)),
  ~greyCols=[2, 3],
  ~greyRows=[2, 8],
)

// ---- clue reading at 15x15, including two-digit clues (10, 12) ------------------
// A real puzzle's clue row/column (from a pasted screenshot). Only the clue strips matter here,
// so the grid is one empty aquarium; this exercises multi-digit segmentation at a wide scale.
{
  let n = 15
  let regions = Belt.Array.makeBy(n, _ => "AAAAAAAAAAAAAAA")
  let fills = Belt.Array.makeBy(n, _ => "...............")
  let rowClues = [12, 9, 5, 4, 7, 9, 9, 5, 2, 4, 5, 1, 12, 5, 3]
  let colClues = [4, 9, 8, 7, 5, 5, 2, 7, 7, 9, 10, 7, 5, 3, 4]
  let img = Fixture.makeImage(~regions, ~fills, ~rowClues, ~colClues, ~cell=40, ~off=44, ~margin=4)
  let px = Pixels.fromBytes(img.width, img.height, img.data)
  switch Parser.parse(px, templates) {
  | Error(msg) => check("15x15 clues: parsed (" ++ msg ++ ")", false)
  | Ok(p) =>
    check("15x15 clues: grid size", p.puzzle.rows == n && p.puzzle.cols == n)
    check("15x15 clues: column clues", p.puzzle.colClues == colClues)
    check("15x15 clues: row clues", p.puzzle.rowClues == rowClues)
  }
}

Js.log("All parser tests passed.")
