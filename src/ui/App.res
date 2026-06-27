// Application logic: turns the parser + solver into the paste → check clues → step UI.
// All browser side-effects go through Browser.res; persistence through Persist.res.

open Puzzle

type session = {
  image: string,
  puzzle: puzzle,
  board: board,
  xs: array<int>,
  ys: array<int>,
}

let templates: ref<array<Digits.template>> = ref([])
let current: ref<option<session>> = ref(None)
let lastDeduction: ref<option<Solver.deduction>> = ref(None)
// The most recent parse, kept so "Fix clue numbers" can reopen the editor with the original
// detected confidences and board.
let lastParsed: ref<option<Parser.parsed>> = ref(None)

// Is canvas readback trustworthy? Render a digit twice: Firefox anti-fingerprinting returns blank
// (no dark pixels) or randomised (the two reads differ) data, both of which fail this check.
let canvasReliable = (): bool => {
  let (_, _, a) = Browser.renderDigit(7)
  let (_, _, b) = Browser.renderDigit(7)
  let dark = ref(0)
  let i = ref(0)
  while i.contents < Belt.Array.length(a) {
    if mod(i.contents, 4) == 0 && Belt.Array.getExn(a, i.contents) < 128 {
      dark := dark.contents + 1
    }
    i := i.contents + 1
  }
  dark.contents > 20 && a == b
}

// Build digit templates from the platform font when canvas is trustworthy (best quality); else
// use the built-in patterns. Done lazily on first upload (inside the user-gesture window).
let buildTemplates = (): unit =>
  if canvasReliable() {
    let ts = []
    for d in 0 to 9 {
      let (w, h, data) = Browser.renderDigit(d)
      let p = Pixels.fromBytes(w, h, data)
      switch Belt.Array.get(Digits.segment(p, 128, {x0: 0, y0: 0, x1: w, y1: h}), 0) {
      | Some(seg) => Belt.Array.push(ts, {Digits.value: d, glyph: Digits.normalize(p, 128, seg)})
      | None => ()
      }
    }
    templates := ts
  } else {
    // Canvas blocked/randomised (Firefox anti-fingerprinting) → real-font templates baked from
    // puzzle-aquarium screenshots.
    templates := BakedGlyphs.templates()
  }

let persist = (s: session): unit =>
  Persist.save({
    imageDataUrl: s.image,
    rows: s.puzzle.rows,
    cols: s.puzzle.cols,
    regionOf: s.puzzle.regionOf,
    rowClues: s.puzzle.rowClues,
    colClues: s.puzzle.colClues,
    cells: Belt.Array.map(s.board, Persist.stateToInt),
    xs: s.xs,
    ys: s.ys,
  })

let cellPx = 42

let statesOf = (s: session): array<int> => Belt.Array.map(s.board, Persist.stateToInt)

let isLookahead = (d: Solver.deduction): bool => d.rule == "Look-ahead" || d.rule == "Look-ahead (trial)"

// Highlight cells for the current step. Forward rules: amber "reason" + the answer (blue water /
// red empty). Look-ahead: the rejected assumption's consequences — purple "would fill", orange
// "would be forced empty" — and the examined cell drawn RED (referred to as "the red cell").
let highlightsFor = (d: Solver.deduction): array<(int, int, string)> => {
  let base = switch d.detail {
  | Some(det) =>
    Belt.Array.concat(
      // Purple = hypothetical "would fill" (distinct from the light-blue REAL water cells);
      // orange = hypothetical "would be forced empty".
      Belt.Array.map(det.fills, ((r, c)) => (r, c, "rgba(150,70,220,0.50)")),
      Belt.Array.map(det.empties, ((r, c)) => (r, c, "rgba(245,150,30,0.50)")),
    )
  | None => Belt.Array.map(d.evidence, ((r, c)) => (r, c, "rgba(242,169,0,0.55)"))
  }
  // The examined / answer cell is coloured by its conclusion: blue = water, red = empty.
  let answer = Belt.Array.map(d.changes, c =>
    (c.row, c.col, c.state == Water ? "rgba(20,90,210,0.85)" : "rgba(214,40,40,0.85)")
  )
  Belt.Array.concat(base, answer)
}

// Draw the parsed puzzle as our own grid (so parse errors are visible), with the screenshot
// kept available behind a toggle.
let renderField = (s: session, highlights: array<(int, int, string)>): unit => {
  Browser.renderField(cellPx, s.puzzle.rows, s.puzzle.cols, s.puzzle.regionOf, statesOf(s), highlights)
  Browser.setHidden("drop", true)
  Browser.setImgSrc("origimg", s.image)
  Browser.setHtml("origwrap", `<button class="toggle-orig" id="toggleorig">Show / hide original screenshot</button>`)
  Browser.onClick("toggleorig", () => Browser.toggleHidden("original"))
}

let confidenceLow = (c: float): bool => c < 0.85

let clueInput = (id: string, value: int, lowConf: bool): string => {
  let cls = lowConf ? "clue low" : "clue"
  `<input id="${id}" value="${Belt.Int.toString(value)}" inputmode="numeric" class="${cls}"/>`
}
let clueSpan = (value: int): string => `<span class="clue">${Belt.Int.toString(value)}</span>`

// Render the column-clue strip (above the grid) and row-clue strip (left of the grid).
let setClueStrips = (colHtml: array<string>, rowHtml: array<string>): unit => {
  Browser.setHtml("colclues", Js.Array2.joinWith(colHtml, ""))
  Browser.setHtml("rowclues", Js.Array2.joinWith(rowHtml, ""))
}

let anyLowConfidence = (): bool =>
  switch lastParsed.contents {
  | Some(pp) =>
    Belt.Array.some(pp.colConfidence, confidenceLow) || Belt.Array.some(pp.rowConfidence, confidenceLow)
  | None => false
  }

let rec renderSolving = (): unit =>
  switch current.contents {
  | None => ()
  | Some(s) =>
    // Clue values shown around the image, aligned to its columns and rows.
    setClueStrips(
      Belt.Array.map(s.puzzle.colClues, clueSpan),
      Belt.Array.map(s.puzzle.rowClues, clueSpan),
    )
    // Keep the low-confidence disclaimer visible, but don't block solving on it.
    Browser.setHtml(
      "cluehead",
      anyLowConfidence()
        ? `<p class="hint">⚠️ Some clue numbers were read with <span class="low-ex">low confidence</span>. If a step looks wrong, click <b>Fix clue numbers</b> below.</p>`
        : "",
    )
    switch Solver.conflict(s.puzzle, s.board) {
    | Some((why, isRow, idx)) =>
      // The current marks can't be completed at all — warn instead of a misleading deduction.
      lastDeduction := None
      renderField(s, [])
      Browser.highlightClue(isRow, idx)
      Browser.setHtml(
        "explain",
        `<p class="rule">No valid solution</p>` ++
        `<p>These marks can't be completed — ${why}. A crossed or filled cell is likely wrong, or a clue was mis-read. Try <b>Fix clue numbers</b>, or re-check the marked cells.</p>`,
      )
      Browser.setHtml(
        "controls",
        `<button id="fix" class="primary">Fix clue numbers</button> <button id="newimg">New puzzle</button>`,
      )
      Browser.onClick("fix", openClueEditor)
      Browser.onClick("newimg", resetToInput)
    | None =>
    let step = Solver.nextStep(s.puzzle, s.board)
    lastDeduction := step
    switch step {
    | Some(d) =>
      renderField(s, highlightsFor(d))
      let hasWater = Belt.Array.some(d.changes, c => c.state == Water)
      let hasAir = Belt.Array.some(d.changes, c => c.state == Air)
      let chips = if isLookahead(d) {
        // The examined cell is coloured by its conclusion (blue=water, red=empty); chips label it
        // and (for explainable look-ahead) the consequence chain.
        let cellChip = hasWater
          ? `<span class="chip water">blue cell → water</span>`
          : `<span class="chip air">red cell → empty</span>`
        cellChip ++
        (switch d.detail {
        | Some(det) =>
          (Belt.Array.length(det.fills) > 0 ? `<span class="chip fill">would fill</span>` : "") ++
          (Belt.Array.length(det.empties) > 0 ? `<span class="chip empty">would be forced empty</span>` : "") ++
          (det.violLine >= 0
            ? `<span class="chip broken">breaks ${det.violIsRow ? "row" : "column"} ${Belt.Int.toString(det.violLine + 1)}</span>`
            : "")
        | None => ""
        })
      } else {
        (hasWater ? `<span class="chip water">fill with water</span>` : "") ++
        (hasAir ? `<span class="chip air">mark empty</span>` : "") ++
        (Belt.Array.length(d.evidence) > 0 ? `<span class="chip why">the reason</span>` : "")
      }
      Browser.setHtml(
        "explain",
        `<p class="rule">${d.rule}</p><div class="chips">${chips}</div>` ++
        `<p>${d.explanation}</p>`,
      )
      switch d.detail {
      | Some(det) => Browser.highlightClue(det.violIsRow, det.violLine)
      | None => ()
      }
      Browser.setHtml(
        "controls",
        `<button id="next" class="primary">Apply &amp; next step</button> ` ++
        `<button id="fix">Fix clue numbers</button> <button id="newimg">New puzzle</button>`,
      )
      Browser.onClick("next", applyAndNext)
      Browser.onClick("fix", openClueEditor)
      Browser.onClick("newimg", resetToInput)
    | None =>
      renderField(s, [])
      let msg = isSolved(s.puzzle, s.board)
        ? "Solved — every cell is decided. 🎉"
        : "No further step follows from logic alone. The puzzle may be mid-guess, or a clue was mis-read — try Fix clue numbers."
      Browser.setHtml("explain", `<p class="rule">Done</p><p>${msg}</p>`)
      Browser.setHtml(
        "controls",
        `<button id="fix">Fix clue numbers</button> <button id="newimg" class="primary">New puzzle</button>`,
      )
      Browser.onClick("fix", openClueEditor)
      Browser.onClick("newimg", resetToInput)
    }
    }
  }
and applyAndNext = (): unit =>
  switch (current.contents, lastDeduction.contents) {
  | (Some(s), Some(d)) =>
    Solver.applyChanges(s.board, s.puzzle, d.changes)
    persist(s)
    renderSolving()
  | _ => ()
  }
and resetToInput = (): unit => {
  current := None
  lastDeduction := None
  lastParsed := None
  setClueStrips([], [])
  Browser.setHtml("cluehead", "")
  Browser.setHtml("explain", "")
  Browser.setHtml("controls", "")
  Browser.setHtml("origwrap", "")
  Browser.setHidden("original", true)
  Browser.setHidden("puzzle", true)
  Browser.setHidden("drop", false) // bring back the paste/upload zone
  Browser.setHtml("message", "")
}
// Open the editable clue strips, prefilled with the current values, to correct misreads.
and openClueEditor = (): unit =>
  switch (lastParsed.contents, current.contents) {
  | (Some(parsed), Some(s)) =>
    setClueStrips(
      Belt.Array.mapWithIndex(s.puzzle.colClues, (c, v) =>
        clueInput("cc" ++ Belt.Int.toString(c), v, confidenceLow(Belt.Array.getExn(parsed.colConfidence, c)))
      ),
      Belt.Array.mapWithIndex(s.puzzle.rowClues, (r, v) =>
        clueInput("rc" ++ Belt.Int.toString(r), v, confidenceLow(Belt.Array.getExn(parsed.rowConfidence, r)))
      ),
    )
    Browser.setHtml(
      "cluehead",
      `<h3>Fix the clues</h3>
       <p class="hint">Edit any wrong numbers (<span class="low-ex">orange</span> = low confidence), then re-solve. Solving restarts from the parsed board with the corrected clues.</p>`,
    )
    renderField(s, [])
    Browser.setHtml("explain", "")
    Browser.setHtml(
      "controls",
      `<button id="confirm" class="primary">Re-solve with these clues</button> <button id="cancel">Cancel</button>`,
    )
    Browser.onClick("cancel", renderSolving)
    Browser.onClick("confirm", () => {
      let readClue = (id, fallback) =>
        Belt.Option.getWithDefault(Belt.Int.fromString(Browser.getValue(id)), fallback)
      let rowClues = Belt.Array.mapWithIndex(s.puzzle.rowClues, (r, v) =>
        readClue("rc" ++ Belt.Int.toString(r), v)
      )
      let colClues = Belt.Array.mapWithIndex(s.puzzle.colClues, (c, v) =>
        readClue("cc" ++ Belt.Int.toString(c), v)
      )
      // Restart from the freshly-parsed board so earlier (possibly wrong) deductions are dropped.
      let s2 = {
        image: s.image,
        puzzle: {...parsed.puzzle, rowClues, colClues},
        board: parsed.board,
        xs: parsed.grid.xs,
        ys: parsed.grid.ys,
      }
      current := Some(s2)
      persist(s2)
      renderSolving()
    })
  | _ => ()
  }

// Parse decoded pixels: start solving, or report a parse error.
let parseAndSolve = (dataUrl: string, w: int, h: int, data: array<int>): unit => {
  switch Parser.parse(Pixels.fromBytes(w, h, data), templates.contents) {
  | Error(msg) =>
    Browser.drawScene(dataUrl, [])
    Browser.setHidden("drop", true)
    setClueStrips([], [])
    Browser.setHtml("origwrap", "")
    Browser.setHtml("cluehead", "")
    Browser.setHtml(
      "explain",
      `<p class="rule">Couldn't read this image</p><p>${msg}</p>` ++
      `<p class="hint">The image above is what was pasted (${Belt.Int.toString(w)}×${Belt.Int.toString(
          h,
        )} px). A tighter crop to just the puzzle usually helps.</p>`,
    )
    Browser.setHtml("controls", `<button id="newimg" class="primary">Try another image</button>`)
    Browser.onClick("newimg", resetToInput)
  | Ok(parsed) =>
    Browser.setHtml("message", "")
    lastParsed := Some(parsed)
    let s = {
      image: dataUrl,
      puzzle: parsed.puzzle,
      board: parsed.board,
      xs: parsed.grid.xs,
      ys: parsed.grid.ys,
    }
    current := Some(s)
    persist(s)
    renderSolving()
  }
}

let onImage = (dataUrl: string): unit => {
  Browser.setHtml("message", "Analysing the screenshot…")
  // Templates on first upload (inside the user-gesture window); canvas-free patterns if the
  // browser blocks/randomises canvas reads.
  if Belt.Array.length(templates.contents) == 0 {
    buildTemplates()
  }
  let done = (w, h, data) => parseAndSolve(dataUrl, w, h, data)
  // PNG: decode the bytes directly (no canvas — works under Firefox anti-fingerprinting). Anything
  // else (e.g. JPEG) or a decode failure falls back to the canvas decoder.
  Browser.decodePng(dataUrl, done, () => Browser.decodeImage(dataUrl, done))
}

let restore = (st: Persist.stored): unit => {
  let puzzle = {
    rows: st.rows,
    cols: st.cols,
    regionOf: st.regionOf,
    rowClues: st.rowClues,
    colClues: st.colClues,
  }
  let board = Belt.Array.map(st.cells, Persist.intToState)
  let grid: Grid.t = {rows: st.rows, cols: st.cols, xs: st.xs, ys: st.ys}
  current := Some({image: st.imageDataUrl, puzzle, board, xs: st.xs, ys: st.ys})
  // Reconstruct enough of the parse so "Fix clue numbers" works after a reload. Confidences are
  // unknown here, so treat them as certain (no orange) and restart from the restored board.
  lastParsed := Some({
    puzzle,
    board,
    grid,
    rowConfidence: Belt.Array.make(st.rows, 1.0),
    colConfidence: Belt.Array.make(st.cols, 1.0),
  })
  renderSolving()
}

let start = (): unit => {
  // Templates are built lazily on the first upload (see onImage), not here: at page load there's
  // no user activation, and Firefox anti-fingerprinting then blanks the canvas reads.
  Browser.onImageInput(onImage)
  switch Persist.load() {
  | Some(st) => restore(st)
  | None => ()
  }
}
