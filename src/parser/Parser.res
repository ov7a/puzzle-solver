// Top-level image parser: pixels in, a `Puzzle` plus current board out. Digit templates are
// injected by the caller (the UI renders them from the platform font). Pure and headless.

type parsed = {
  puzzle: Puzzle.puzzle,
  board: Puzzle.board,
  grid: Grid.t, // line positions, so the UI can map cells back to image pixels
  rowConfidence: array<float>, // per-row-clue match score, 1.0 = certain, low = please check
  colConfidence: array<float>,
}

let parse = (p: Pixels.t, templates: array<Digits.template>): result<parsed, string> => {
  switch Grid.detect(p) {
  | Error(msg) => Error(msg)
  | Ok(g) =>
    let threshold = Grid.darkThreshold(p)
    // Clue digits use a more lenient cut so greyed-out numbers are still read.
    let clueInk = Grid.inkThreshold(p)
    let board = Classify.classifyBoard(p, g)
    let regionOf = Regions.detect(p, g, threshold)

    let topY = Belt.Array.getExn(g.ys, 0)
    let leftX = Belt.Array.getExn(g.xs, 0)
    let pitch = Belt.Array.getExn(g.xs, 1) - leftX
    // Pad clue boxes inward so the grid's border lines never leak in as phantom digits.
    let pad = 2 + pitch / 10
    // Clues sit in the one-cell-wide strip immediately above / left of the grid. Reading only
    // that strip (rather than out to the image edge) avoids any outer frame or page margin.
    let clueTop = topY - pitch < 0 ? 0 : topY - pitch
    let clueLeft = leftX - pitch < 0 ? 0 : leftX - pitch

    let readClue = (b: Digits.box): (int, float) =>
      switch Digits.recognizeNumber(p, clueInk, b, templates) {
      | Some((v, conf)) => (v, conf)
      | None => (0, 0.0)
      }

    let colClues = Belt.Array.make(g.cols, 0)
    let colConfidence = Belt.Array.make(g.cols, 0.0)
    for c in 0 to g.cols - 1 {
      let (v, conf) = readClue({
        x0: Belt.Array.getExn(g.xs, c) + pad,
        y0: clueTop,
        x1: Belt.Array.getExn(g.xs, c + 1) - pad,
        y1: topY - pad,
      })
      Belt.Array.setExn(colClues, c, v)
      Belt.Array.setExn(colConfidence, c, conf)
    }

    let rowClues = Belt.Array.make(g.rows, 0)
    let rowConfidence = Belt.Array.make(g.rows, 0.0)
    for r in 0 to g.rows - 1 {
      let (v, conf) = readClue({
        x0: clueLeft,
        y0: Belt.Array.getExn(g.ys, r) + pad,
        x1: leftX - pad,
        y1: Belt.Array.getExn(g.ys, r + 1) - pad,
      })
      Belt.Array.setExn(rowClues, r, v)
      Belt.Array.setExn(rowConfidence, r, conf)
    }

    Ok({
      puzzle: {rows: g.rows, cols: g.cols, regionOf, rowClues, colClues},
      board,
      grid: g,
      rowConfidence,
      colConfidence,
    })
  }
}
