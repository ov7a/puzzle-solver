// The deduction engine. PURE logic over `Puzzle` types — the readable heart of the app.
//
// Each public step returns at most one `deduction`: a small set of forced cell changes
// plus a human explanation of *why*. Rules are tried cheapest-first so the explanation a
// user sees is always the simplest reason a cell is forced.

open Puzzle

type change = {row: int, col: int, state: cellState}

// Extra visual detail for a look-ahead step: the consequence cells of the rejected assumption
// and which clue it ends up breaking, so the UI can draw the whole chain.
type traceDetail = {
  fills: array<(int, int)>, // cells that would fill with water under the rejected assumption
  empties: array<(int, int)>, // cells that would be forced empty as a consequence
  violIsRow: bool, // the broken clue lives on a row (true) or column (false)
  violLine: int, // its index
}

type deduction = {
  changes: array<change>, // the cells this step fills (highlighted as the "answer")
  evidence: array<(int, int)>, // the cells that justify it (highlighted as the "reason")
  rule: string,
  explanation: string,
  detail: option<traceDetail>, // present only for look-ahead steps
}

let applyChanges = (b: board, p: puzzle, changes: array<change>): unit =>
  Belt.Array.forEach(changes, c => Belt.Array.setExn(b, idx(p, c.row, c.col), c.state))

// ---- consistency check (used by the backtracking fallback) --------------------

// True if `b` could still extend to a valid solution. Checks edge-clue bounds and the
// per-aquarium physics (no air below water; within a row an aquarium is all-one-state).
let consistent = (p: puzzle, b: board): bool => {
  let ok = ref(true)

  // Row / column clue bounds: water must not exceed the clue, and water+unknown must reach it.
  let checkLine = (cells: array<cellState>, clue: int) => {
    let water = Belt.Array.keep(cells, s => s == Water)->Belt.Array.length
    let unknown = Belt.Array.keep(cells, s => s == Unknown)->Belt.Array.length
    if water > clue || water + unknown < clue {
      ok := false
    }
  }
  for r in 0 to p.rows - 1 {
    checkLine(Belt.Array.makeBy(p.cols, c => get(p, b, r, c)), Belt.Array.getExn(p.rowClues, r))
  }
  for c in 0 to p.cols - 1 {
    checkLine(Belt.Array.makeBy(p.rows, r => get(p, b, r, c)), Belt.Array.getExn(p.colClues, c))
  }

  // Per-aquarium physics.
  for region in 0 to regionCount(p) - 1 {
    let cells = cellsOfRegion(p, region)
    let waterTop = ref(p.rows) // smallest row holding water
    let airBottom = ref(-1) // largest row holding air
    Belt.Array.forEach(cells, ((r, c)) =>
      switch get(p, b, r, c) {
      | Water => waterTop := Js.Math.min_int(waterTop.contents, r)
      | Air => airBottom := Js.Math.max_int(airBottom.contents, r)
      | Unknown => ()
      }
    )
    // Air must never sit below water in the same aquarium.
    if airBottom.contents >= waterTop.contents {
      ok := false
    }
  }
  ok.contents
}

// Safety net: a deduction is only allowed if applying it keeps the board consistent. Image
// parsing can mis-detect an aquarium border (faint lines), which would let a rule "deduce" an
// impossible move (e.g. more water than a clue allows). We reject any such step so every hint
// shown to the user is genuinely valid, even on an imperfectly-parsed puzzle.
let consistentAfter = (p: puzzle, b: board, changes: array<change>): bool => {
  let trial = copy(b)
  applyChanges(trial, p, changes)
  consistent(p, trial)
}

// "3 cells" / "1 cell": a count followed by a noun, pluralised with a trailing "s" unless it's 1.
let plural = (n: int, word: string): string =>
  Belt.Int.toString(n) ++ " " ++ word ++ (n == 1 ? "" : "s")

// ---- rule 1: water level within an aquarium -----------------------------------

// An aquarium's water sits at one flat level across its full width. So a known water cell forces
// every same-aquarium cell at or below it (same level, then lower), and a known air cell forces
// every same-aquarium cell at or above it. Each step reveals the one row nearest the evidence.
let aquariumLevel = (p: puzzle, b: board): option<deduction> => {
  let result = ref(None)
  let region = ref(0)
  while result.contents == None && region.contents < regionCount(p) {
    let cells = cellsOfRegion(p, region.contents)
    let waterTop = ref(p.rows)
    let airBottom = ref(-1)
    Belt.Array.forEach(cells, ((r, c)) =>
      switch get(p, b, r, c) {
      | Water => waterTop := Js.Math.min_int(waterTop.contents, r)
      | Air => airBottom := Js.Math.max_int(airBottom.contents, r)
      | Unknown => ()
      }
    )
    let all = []
    Belt.Array.forEach(cells, ((r, c)) =>
      if get(p, b, r, c) == Unknown {
        if r >= waterTop.contents {
          Belt.Array.push(all, {row: r, col: c, state: Water})
        } else if r <= airBottom.contents {
          Belt.Array.push(all, {row: r, col: c, state: Air})
        }
      }
    )
    // Reveal only ONE line (one row of this aquarium) per step, so each hint is easy to follow:
    // the line nearest the known water/air. Later steps extend it.
    let waters = Belt.Array.keep(all, ch => ch.state == Water)
    let (changes, isWater, changedRow) = if Belt.Array.length(waters) > 0 {
      let topRow = Belt.Array.reduce(waters, p.rows, (m, ch) => ch.row < m ? ch.row : m)
      (Belt.Array.keep(waters, ch => ch.row == topRow), true, topRow)
    } else {
      let botRow = Belt.Array.reduce(all, -1, (m, ch) => ch.row > m ? ch.row : m)
      (Belt.Array.keep(all, ch => ch.row == botRow), false, botRow)
    }
    if Belt.Array.length(changes) > 0 && consistentAfter(p, b, changes) {
      // Highlight only this level (the aquarium's cells in the row being filled).
      let evidence = Belt.Array.keep(cells, ((r, _)) => r == changedRow)
      let sameLevel = isWater ? changedRow == waterTop.contents : changedRow == airBottom.contents
      let these = Belt.Array.length(changes) == 1 ? "this cell is" : "these cells are"
      let explanation = switch (isWater, sameLevel) {
      | (true, true) => `There's already water at this level in the aquarium, so ${these} water too.`
      | (true, false) => `This aquarium holds water above, so ${these} water too.`
      | (false, true) => `This level of the aquarium is already empty, so ${these} empty too.`
      | (false, false) => `There's an empty cell below in this aquarium, so ${these} empty too.`
      }
      result := Some({changes, evidence, rule: "Aquarium level", explanation, detail: None})
    }
    region := region.contents + 1
  }
  result.contents
}

// ---- rule 2: line counting ----------------------------------------------------

// If a row/column already has all its water, the rest is empty; if it needs exactly as
// many as it has unknowns, they are all water.
let lineCounting = (p: puzzle, b: board): option<deduction> => {
  let consider = (cells: array<(int, int, cellState)>, clue: int, label: string): option<
    deduction,
  > => {
    let water = Belt.Array.keep(cells, ((_, _, s)) => s == Water)->Belt.Array.length
    let unknowns = Belt.Array.keep(cells, ((_, _, s)) => s == Unknown)
    let needed = clue - water
    let lineCells = Belt.Array.map(cells, ((r, c, _)) => (r, c))
    let accept = (changes, rule, explanation) =>
      consistentAfter(p, b, changes) ? Some({changes, evidence: lineCells, rule, explanation, detail: None}) : None
    if Belt.Array.length(unknowns) == 0 {
      None
    } else if needed == 0 {
      accept(
        Belt.Array.map(unknowns, ((r, c, _)) => {row: r, col: c, state: Air}),
        "Line full",
        `${label} already has its ${plural(clue, "water cell")}, so every remaining cell in it is empty.`,
      )
    } else if needed == Belt.Array.length(unknowns) {
      accept(
        Belt.Array.map(unknowns, ((r, c, _)) => {row: r, col: c, state: Water}),
        "Line forced",
        needed == 1
          ? `${label} needs 1 more water cell and has exactly one unknown cell left, so it is water.`
          : `${label} needs ${plural(needed, "more water cell")} and has exactly that many unknown cells left, so they are all water.`,
      )
    } else {
      None
    }
  }

  let result = ref(None)
  let r = ref(0)
  while result.contents == None && r.contents < p.rows {
    let row = r.contents
    let cells = Belt.Array.makeBy(p.cols, c => (row, c, get(p, b, row, c)))
    result :=
      consider(cells, Belt.Array.getExn(p.rowClues, row), `Row ${Belt.Int.toString(row + 1)}`)
    r := row + 1
  }
  let c = ref(0)
  while result.contents == None && c.contents < p.cols {
    let col = c.contents
    let cells = Belt.Array.makeBy(p.rows, r => (r, col, get(p, b, r, col)))
    result :=
      consider(cells, Belt.Array.getExn(p.colClues, col), `Column ${Belt.Int.toString(col + 1)}`)
    c := col + 1
  }
  result.contents
}

// ---- rule 3: per-row aquarium subset-sum --------------------------------------

// Within one row, every cell of a given aquarium has the same state (the level is uniform
// across the aquarium's full width). So a row's clue is a sum of whole-aquarium group sizes.
// We enumerate which still-unknown groups can be water and force any group that is water in
// every valid combination (or air in every valid combination).
type group = {region: int, cols: array<int>, mutable state: cellState}

let rowSubsetSum = (p: puzzle, b: board): option<deduction> => {
  let result = ref(None)
  let r = ref(0)
  while result.contents == None && r.contents < p.rows {
    let row = r.contents
    let groups: array<group> = []
    for col in 0 to p.cols - 1 {
      let reg = regionAt(p, row, col)
      let g = switch Belt.Array.getBy(groups, g => g.region == reg) {
      | Some(g) => g
      | None =>
        let g = {region: reg, cols: [], state: Unknown}
        Belt.Array.push(groups, g)
        g
      }
      Belt.Array.push(g.cols, col)
      switch get(p, b, row, col) {
      | Water => g.state = Water
      | Air => if g.state == Unknown { g.state = Air }
      | Unknown => ()
      }
    }

    let knownWater =
      Belt.Array.keep(groups, g => g.state == Water)
      ->Belt.Array.reduce(0, (n, g) => n + Belt.Array.length(g.cols))
    let unknownGroups = Belt.Array.keep(groups, g => g.state == Unknown)
    let remaining = Belt.Array.getExn(p.rowClues, row) - knownWater
    let k = Belt.Array.length(unknownGroups)

    if k > 0 && k <= 20 {
      let canBeWater = Belt.Array.make(k, false)
      let canBeAir = Belt.Array.make(k, false)
      let total = lsl(1, k)
      for mask in 0 to total - 1 {
        let sum = ref(0)
        for i in 0 to k - 1 {
          if land(mask, lsl(1, i)) != 0 {
            sum := sum.contents + Belt.Array.length(Belt.Array.getExn(unknownGroups, i).cols)
          }
        }
        if sum.contents == remaining {
          for i in 0 to k - 1 {
            if land(mask, lsl(1, i)) != 0 {
              Belt.Array.setExn(canBeWater, i, true)
            } else {
              Belt.Array.setExn(canBeAir, i, true)
            }
          }
        }
      }
      let changes = []
      let forcedAirWidths = []
      let forcedWaterWidths = []
      for i in 0 to k - 1 {
        let g = Belt.Array.getExn(unknownGroups, i)
        let forced = if Belt.Array.getExn(canBeWater, i) && !Belt.Array.getExn(canBeAir, i) {
          Some(Water)
        } else if Belt.Array.getExn(canBeAir, i) && !Belt.Array.getExn(canBeWater, i) {
          Some(Air)
        } else {
          None
        }
        switch forced {
        | Some(Water) =>
          Belt.Array.forEach(g.cols, col => Belt.Array.push(changes, {row, col, state: Water}))
          Belt.Array.push(forcedWaterWidths, Belt.Array.length(g.cols))
        | Some(Air) =>
          Belt.Array.forEach(g.cols, col => Belt.Array.push(changes, {row, col, state: Air}))
          Belt.Array.push(forcedAirWidths, Belt.Array.length(g.cols))
        | _ => ()
        }
      }
      if Belt.Array.length(changes) > 0 && consistentAfter(p, b, changes) {
        // Spell out the actual arithmetic: the target, the whole-aquarium widths in play, and
        // why each forced aquarium can't (red) or must (blue) be part of every total that fits.
        let clue = Belt.Array.getExn(p.rowClues, row)
        let fmt = ws => Js.Array2.joinWith(Belt.Array.map(ws, Belt.Int.toString), ", ")
        let widths = Belt.Array.map(unknownGroups, g => Belt.Array.length(g.cols))
        let label = (ws, noun) => Belt.Array.length(ws) > 1 ? noun ++ "s" : noun
        let intro =
          `In this row, the sum of whole-aquarium widths must be ${Belt.Int.toString(clue)}. ` ++
          (knownWater > 0
            ? `${plural(knownWater, "cell")} ${knownWater == 1
                  ? "is"
                  : "are"} already water, leaving ${Belt.Int.toString(remaining)} to place. `
            : ``) ++
          `The undecided aquariums have widths ${fmt(widths)}. `
        let sumW = ws => Belt.Array.reduce(ws, 0, (a, w) => a + w)
        let airPart =
          Belt.Array.length(forcedAirWidths) > 0
            ? `No combination of them adding up to ${Belt.Int.toString(
                remaining,
              )} can include the ${label(forcedAirWidths, "red aquarium")} (${label(
                forcedAirWidths,
                "width",
              )} ${fmt(forcedAirWidths)}), so the ${sumW(forcedAirWidths) == 1 ? "red cell must be empty" : "red cells must be empty"}. `
            : ``
        let waterPart =
          Belt.Array.length(forcedWaterWidths) > 0
            ? `Every combination adding up to ${Belt.Int.toString(
                remaining,
              )} includes the ${label(forcedWaterWidths, "blue aquarium")} (${label(
                forcedWaterWidths,
                "width",
              )} ${fmt(forcedWaterWidths)}), so the ${sumW(forcedWaterWidths) == 1 ? "blue cell must be water" : "blue cells must be water"}. `
            : ``
        // Simplest case: the forced-empty aquariums are each wider than the water this row still
        // needs, so they trivially can't be filled — no combination reasoning required.
        let allAirTooWide =
          Belt.Array.length(forcedWaterWidths) == 0 &&
          Belt.Array.length(forcedAirWidths) > 0 &&
          Belt.Array.every(forcedAirWidths, w => w > remaining)
        let explanation = if allAirTooWide {
          Belt.Array.length(forcedAirWidths) == 1
            ? `This row needs only ${plural(remaining, "water cell")}, but the red aquarium is ${Belt.Int.toString(
                  Belt.Array.getExn(forcedAirWidths, 0),
                )} wide — too big to fit, so its cells are empty.`
            : `This row needs only ${plural(remaining, "water cell")}, but each red aquarium is wider than that (widths ${fmt(forcedAirWidths)}), so their cells are empty.`
        } else {
          Js.String2.trim(intro ++ airPart ++ waterPart)
        }
        result := Some({
          changes,
          evidence: Belt.Array.makeBy(p.cols, c => (row, c)),
          rule: "Row aquarium fit",
          explanation,
          detail: None,
        })
      }
    }
    r := row + 1
  }
  result.contents
}

// ---- rule 4: per-aquarium water-level elimination -----------------------------

// An aquarium has a single water level: for some threshold row L, every cell at row >= L is
// water and every cell above is air. That gives only a handful of candidate fillings. We keep
// the candidates that are consistent with the cells already known AND with every row/column
// clue, then force any cell that comes out the same in all surviving candidates. This is the
// core human technique — pure elimination over one aquarium's finite states, never a guess.
let aquariumLevels = (p: puzzle, b: board): option<deduction> => {
  let result = ref(None)
  let region = ref(0)
  while result.contents == None && region.contents < regionCount(p) {
    let cells = cellsOfRegion(p, region.contents)
    let minRow = Belt.Array.reduce(cells, p.rows, (m, (r, _)) => r < m ? r : m)
    let maxRow = Belt.Array.reduce(cells, -1, (m, (r, _)) => r > m ? r : m)
    // Candidate levels L in [minRow, maxRow+1]: water where row >= L (L=minRow → full, L=maxRow+1 → empty).
    let feasible = []
    for l in minRow to maxRow + 1 {
      let okKnown = Belt.Array.every(cells, ((r, c)) => {
        let want = r >= l ? Water : Air
        let cur = get(p, b, r, c)
        cur == Unknown || cur == want
      })
      if okKnown {
        let trial = copy(b)
        Belt.Array.forEach(cells, ((r, c)) =>
          Belt.Array.setExn(trial, idx(p, r, c), r >= l ? Water : Air)
        )
        if consistent(p, trial) {
          Belt.Array.push(feasible, l)
        }
      }
    }
    if Belt.Array.length(feasible) > 0 {
      let changes = []
      Belt.Array.forEach(cells, ((r, c)) =>
        if get(p, b, r, c) == Unknown {
          let allWater = Belt.Array.every(feasible, l => r >= l)
          let allAir = Belt.Array.every(feasible, l => r < l)
          if allWater {
            Belt.Array.push(changes, {row: r, col: c, state: Water})
          } else if allAir {
            Belt.Array.push(changes, {row: r, col: c, state: Air})
          }
        }
      )
      if Belt.Array.length(changes) > 0 {
        // Name the single binding line, and force ONLY that line's cells this step — the rest of
        // the aquarium follows by the simple same-level rule on later steps, so the highlight (and
        // the deduction) stays focused on the column/row that actually drives it.
        let minLevel = Belt.Array.reduce(feasible, p.rows + 1, (m, l) => l < m ? l : m)
        let maxLevel = Belt.Array.reduce(feasible, -1, (m, l) => l > m ? l : m)
        // Board with this aquarium pinned to the given level (water where row >= level).
        let trialAt = lvl => {
          let t = copy(b)
          Belt.Array.forEach(cells, ((r, c)) =>
            Belt.Array.setExn(t, idx(p, r, c), r >= lvl ? Water : Air)
          )
          t
        }
        let waterOf = ls => Belt.Array.keep(ls, s => s == Water)->Belt.Array.length
        let unkOf = ls => Belt.Array.keep(ls, s => s == Unknown)->Belt.Array.length
        let rowStates = (t, r) => Belt.Array.makeBy(p.cols, c => get(p, t, r, c))
        let colStates = (t, c) => Belt.Array.makeBy(p.rows, r => get(p, t, r, c))
        // First line that can no longer reach its clue. Returns (label, clue, isRow, index).
        let shortLine = t => {
          let found = ref(None)
          let chk = (ls, clue, label, isRow, i) =>
            if found.contents == None && waterOf(ls) + unkOf(ls) < clue {
              found := Some((label, clue, isRow, i))
            }
          for r in 0 to p.rows - 1 { chk(rowStates(t, r), Belt.Array.getExn(p.rowClues, r), `Row ${Belt.Int.toString(r + 1)}`, true, r) }
          for c in 0 to p.cols - 1 { chk(colStates(t, c), Belt.Array.getExn(p.colClues, c), `Column ${Belt.Int.toString(c + 1)}`, false, c) }
          found.contents
        }
        // First line that would hold more water than its clue allows.
        let exceedLine = t => {
          let found = ref(None)
          let chk = (ls, clue, label, isRow, i) =>
            if found.contents == None && waterOf(ls) > clue {
              found := Some((label, clue, isRow, i))
            }
          for r in 0 to p.rows - 1 { chk(rowStates(t, r), Belt.Array.getExn(p.rowClues, r), `Row ${Belt.Int.toString(r + 1)}`, true, r) }
          for c in 0 to p.cols - 1 { chk(colStates(t, c), Belt.Array.getExn(p.colClues, c), `Column ${Belt.Int.toString(c + 1)}`, false, c) }
          found.contents
        }
        let hasWater = Belt.Array.some(changes, ch => ch.state == Water)
        let hasAir = Belt.Array.some(changes, ch => ch.state == Air)
        let reasonWater = hasWater ? shortLine(trialAt(maxLevel + 1)) : None
        let reasonAir = hasAir ? exceedLine(trialAt(minLevel - 1)) : None
        // Keep only the binding line's cells (fall back to all if the line can't be pinned).
        let restrict = (chs, reason) =>
          switch reason {
          | Some((_, _, isRow, i)) =>
            let f = Belt.Array.keep(chs, ch => isRow ? ch.row == i : ch.col == i)
            Belt.Array.length(f) > 0 ? f : chs
          | None => chs
          }
        let waterCh = restrict(Belt.Array.keep(changes, ch => ch.state == Water), reasonWater)
        let airCh = restrict(Belt.Array.keep(changes, ch => ch.state == Air), reasonAir)
        let nWater = Belt.Array.length(waterCh)
        let nAir = Belt.Array.length(airCh)
        let waterPart = switch reasonWater {
        | Some((label, clue, isRow, _)) =>
          ` ${label} can't reach its ${plural(clue, "water cell")} unless this aquarium fills at least ${plural(nWater, isRow ? "cell" : "row")}.`
        | None => nWater > 0 ? ` ${nWater == 1 ? "This cell" : "These cells"} must be water to keep every count satisfiable.` : ``
        }
        let airPart = switch reasonAir {
        | Some((label, clue, _, _)) => ` ${label} would exceed its ${plural(clue, "water cell")} if this aquarium rose any higher.`
        | None => nAir > 0 ? ` ${nAir == 1 ? "This cell" : "These cells"} must be empty to keep every count satisfiable.` : ``
        }
        // Highlight only the aquarium cells on the binding line(s).
        let evidenceLine = reason =>
          switch reason {
          | Some((_, _, isRow, i)) => Belt.Array.keep(cells, ((r, c)) => isRow ? r == i : c == i)
          | None => []
          }
        let evid = Belt.Array.concat(evidenceLine(reasonWater), evidenceLine(reasonAir))
        result := Some({
          changes: Belt.Array.concat(waterCh, airCh),
          evidence: Belt.Array.length(evid) > 0 ? evid : cells,
          rule: "Aquarium level",
          explanation: Js.String2.trim(waterPart ++ airPart),
          detail: None,
        })
      }
    }
    region := region.contents + 1
  }
  result.contents
}

// ---- rule: water-level interval propagation (rows + columns) ------------------

// Stronger forward technique AND the engine behind explainable look-ahead. Each aquarium's
// water level is an interval [lo,hi] (water where row >= level). We tighten the intervals using
// row counts (an aquarium is all-or-nothing in a row → subset-sum over the still-free ones) and
// column counts (bounds consistency on partial contributions), to a fixpoint. Returns the cells
// newly forced, plus a human-readable reason if the board turns out to be unsatisfiable.
type lpReg = {cells: array<(int, int)>, mutable lo: int, mutable hi: int}

let canSum = (sizes: array<int>, target: int): bool =>
  if target < 0 {
    false
  } else {
    let dp = Belt.Array.make(target + 1, false)
    Belt.Array.setExn(dp, 0, true)
    Belt.Array.forEach(sizes, s =>
      if s <= target {
        let v = ref(target)
        while v.contents >= s {
          if Belt.Array.getExn(dp, v.contents - s) {
            Belt.Array.setExn(dp, v.contents, true)
          }
          v := v.contents - 1
        }
      }
    )
    Belt.Array.getExn(dp, target)
  }

// Returns (forced cells, contradiction reason if unsatisfiable, rounds-until-contradiction).
// The round count is a "shortness" measure: a contradiction found in round 1 is a direct
// consequence; later rounds mean a longer chain. Look-ahead uses it to pick the clearest hint.
let levelPropagate = (p: puzzle, b: board): (array<change>, option<(string, bool, int)>, int) => {
  let regs = Belt.Array.makeBy(regionCount(p), region => {
    let cells = cellsOfRegion(p, region)
    let lo = ref(Belt.Array.reduce(cells, p.rows, (m, (r, _)) => r < m ? r : m))
    let hi = ref(Belt.Array.reduce(cells, -1, (m, (r, _)) => r > m ? r : m) + 1)
    Belt.Array.forEach(cells, ((r, c)) =>
      switch get(p, b, r, c) {
      | Water => if r < hi.contents { hi := r }
      | Air => if r + 1 > lo.contents { lo := r + 1 }
      | Unknown => ()
      }
    )
    {cells, lo: lo.contents, hi: hi.contents}
  })
  let bad = ref(None)
  let badRound = ref(0)
  let changed = ref(true)
  let guard = ref(0)
  // setBad records the reason text plus which clue line broke (isRow, index) for highlighting.
  let setBad = (msg, isRow, line) =>
    if bad.contents == None {
      bad := Some((msg, isRow, line))
      badRound := guard.contents
    }
  while changed.contents && bad.contents == None && guard.contents < 2000 {
    changed := false
    guard := guard.contents + 1
    Belt.Array.forEach(regs, reg =>
      if reg.lo > reg.hi { setBad("an aquarium would have no possible water level", false, -1) }
    )
    // rows: an aquarium is wholly water or wholly empty within a row
    let r = ref(0)
    while bad.contents == None && r.contents < p.rows {
      let row = r.contents
      let sizeIn = reg => Belt.Array.keep(reg.cells, ((rr, _)) => rr == row)->Belt.Array.length
      let present = Belt.Array.keep(regs, reg => sizeIn(reg) > 0)
      let known = ref(0)
      let free = []
      Belt.Array.forEach(present, reg =>
        if reg.hi <= row {
          known := known.contents + sizeIn(reg)
        } else if reg.lo > row {
          ()
        } else {
          Belt.Array.push(free, reg)
        }
      )
      let clue = Belt.Array.getExn(p.rowClues, row)
      let need = clue - known.contents
      let tot = Belt.Array.reduce(free, 0, (a, reg) => a + sizeIn(reg))
      if need < 0 {
        setBad(`row ${Belt.Int.toString(row + 1)} would be forced to hold more than its clue of ${Belt.Int.toString(clue)} water`, true, row)
      } else if need > tot {
        setBad(`row ${Belt.Int.toString(row + 1)} can reach only ${Belt.Int.toString(known.contents + tot)} water but its clue is ${Belt.Int.toString(clue)}`, true, row)
      } else {
        Belt.Array.forEachWithIndex(free, (fi, reg) => {
          let others = []
          Belt.Array.forEachWithIndex(free, (fj, x) => if fj != fi { Belt.Array.push(others, sizeIn(x)) })
          let sz = sizeIn(reg)
          let canW = canSum(others, need - sz)
          let canA = canSum(others, need)
          if canW && !canA && reg.hi > row { reg.hi = row; changed := true }
          if canA && !canW && reg.lo <= row { reg.lo = row + 1; changed := true }
        })
      }
      r := r.contents + 1
    }
    // columns: bounds consistency on each aquarium's (partial) bottom-up contribution
    let c = ref(0)
    while bad.contents == None && c.contents < p.cols {
      let col = c.contents
      let contrib = (reg, lvl) =>
        Belt.Array.keep(reg.cells, ((rr, cc)) => cc == col && rr >= lvl)->Belt.Array.length
      let present = Belt.Array.keep(regs, reg => Belt.Array.some(reg.cells, ((_, cc)) => cc == col))
      let minC = reg => contrib(reg, reg.hi)
      let maxC = reg => contrib(reg, reg.lo)
      let sMin = Belt.Array.reduce(present, 0, (a, reg) => a + minC(reg))
      let sMax = Belt.Array.reduce(present, 0, (a, reg) => a + maxC(reg))
      let clue = Belt.Array.getExn(p.colClues, col)
      if clue < sMin {
        setBad(`column ${Belt.Int.toString(col + 1)} would be forced to hold more than its clue of ${Belt.Int.toString(clue)} water`, false, col)
      } else if clue > sMax {
        setBad(`column ${Belt.Int.toString(col + 1)} can reach only ${Belt.Int.toString(sMax)} water but its clue is ${Belt.Int.toString(clue)}`, false, col)
      } else {
        Belt.Array.forEach(present, reg => {
          let reqLo = clue - (sMax - maxC(reg))
          let reqHi = clue - (sMin - minC(reg))
          while reg.lo < reg.hi && contrib(reg, reg.lo) > reqHi {
            reg.lo = reg.lo + 1
            changed := true
          }
          while reg.hi > reg.lo && contrib(reg, reg.hi) < reqLo {
            reg.hi = reg.hi - 1
            changed := true
          }
        })
      }
      c := c.contents + 1
    }
  }
  let changes = []
  Belt.Array.forEach(regs, reg =>
    Belt.Array.forEach(reg.cells, ((r, c)) =>
      if get(p, b, r, c) == Unknown {
        if reg.hi <= r {
          Belt.Array.push(changes, {row: r, col: c, state: Water})
        } else if reg.lo > r {
          Belt.Array.push(changes, {row: r, col: c, state: Air})
        }
      }
    )
  )
  (changes, bad.contents, badRound.contents)
}

// Note: `levelPropagate` is NOT exposed as a standalone forward hint. A wrapper rule once sat
// here ("Water level"), but the per-aquarium elimination rule above plus the step-by-step loop
// dominate it — across 20k random puzzles it never once fired before the other rules. The
// propagator still earns its keep as the engine behind look-ahead (below) and `conflict`.
let noBacktrackStep = (p: puzzle, b: board): option<deduction> =>
  switch aquariumLevel(p, b) {
  | Some(_) as d => d
  | None =>
    switch lineCounting(p, b) {
    | Some(_) as d => d
    | None =>
      switch rowSubsetSum(p, b) {
      | Some(_) as d => d
      | None => aquariumLevels(p, b)
      }
    }
  }

// ---- complete solver (assigns every aquarium a level) -------------------------

// Used only by look-ahead, not for the forward hints. Searches over each aquarium's possible
// water levels with row/column-clue pruning. Bounded by a node cap: if it gives up we report
// `GaveUp` rather than a (possibly wrong) "no solution", keeping look-ahead sound.
type outcome = Solved(board) | NoSolution | GaveUp

let solveComplete = (p: puzzle, start: board): outcome => {
  let k = regionCount(p)
  let cellsByRegion = Belt.Array.makeBy(k, region => cellsOfRegion(p, region))
  // Process larger aquariums first — they prune the search faster.
  let order = Belt.SortArray.stableSortBy(Belt.Array.makeBy(k, i => i), (a, b2) =>
    Belt.Array.length(Belt.Array.getExn(cellsByRegion, b2)) -
      Belt.Array.length(Belt.Array.getExn(cellsByRegion, a))
  )
  let cells = Belt.Array.map(order, region => Belt.Array.getExn(cellsByRegion, region))
  // For each aquarium (in order), the water-cell set for every level still consistent with `start`.
  let cands = Belt.Array.map(cells, cs => {
    let minR = Belt.Array.reduce(cs, p.rows, (m, (r, _)) => r < m ? r : m)
    let maxR = Belt.Array.reduce(cs, -1, (m, (r, _)) => r > m ? r : m)
    let acc = []
    for l in minR to maxR + 1 {
      let ok = Belt.Array.every(cs, ((r, c)) => {
        let cur = Belt.Array.getExn(start, idx(p, r, c))
        cur == Unknown || cur == (r >= l ? Water : Air)
      })
      if ok {
        Belt.Array.push(acc, Belt.Array.keep(cs, ((r, _)) => r >= l))
      }
    }
    acc
  })
  // Suffix sums: most water still placeable per row/col by aquariums i..end (for pruning).
  let remRows = Belt.Array.makeBy(k + 1, _ => Belt.Array.make(p.rows, 0))
  let remCols = Belt.Array.makeBy(k + 1, _ => Belt.Array.make(p.cols, 0))
  for i in k - 1 downto 0 {
    for r in 0 to p.rows - 1 {
      Belt.Array.setExn(remRows[i], r, Belt.Array.getExn(remRows[i + 1], r))
    }
    for c in 0 to p.cols - 1 {
      Belt.Array.setExn(remCols[i], c, Belt.Array.getExn(remCols[i + 1], c))
    }
    Belt.Array.forEach(Belt.Array.getExn(cells, i), ((r, c)) => {
      Belt.Array.setExn(remRows[i], r, Belt.Array.getExn(remRows[i], r) + 1)
      Belt.Array.setExn(remCols[i], c, Belt.Array.getExn(remCols[i], c) + 1)
    })
  }
  let rowW = Belt.Array.make(p.rows, 0)
  let colW = Belt.Array.make(p.cols, 0)
  let assign = Belt.Array.make(k, 0)
  let nodes = ref(0)
  let gaveUp = ref(false)
  let cap = 500000
  let bump = (water, d) =>
    Belt.Array.forEach(water, ((r, c)) => {
      Belt.Array.setExn(rowW, r, Belt.Array.getExn(rowW, r) + d)
      Belt.Array.setExn(colW, c, Belt.Array.getExn(colW, c) + d)
    })
  let rec dfs = i =>
    if gaveUp.contents {
      false
    } else {
      nodes := nodes.contents + 1
      if nodes.contents > cap {
        gaveUp := true
        false
      } else {
        let feasible = ref(true)
        for r in 0 to p.rows - 1 {
          let w = Belt.Array.getExn(rowW, r)
          if w > Belt.Array.getExn(p.rowClues, r) || w + Belt.Array.getExn(remRows[i], r) < Belt.Array.getExn(p.rowClues, r) {
            feasible := false
          }
        }
        for c in 0 to p.cols - 1 {
          let w = Belt.Array.getExn(colW, c)
          if w > Belt.Array.getExn(p.colClues, c) || w + Belt.Array.getExn(remCols[i], c) < Belt.Array.getExn(p.colClues, c) {
            feasible := false
          }
        }
        if !feasible.contents {
          false
        } else if i == k {
          true
        } else {
          let cs = Belt.Array.getExn(cands, i)
          let found = ref(false)
          let j = ref(0)
          while !found.contents && j.contents < Belt.Array.length(cs) {
            let water = Belt.Array.getExn(cs, j.contents)
            bump(water, 1)
            Belt.Array.setExn(assign, i, j.contents)
            if dfs(i + 1) {
              found := true
            } else {
              bump(water, -1)
            }
            j := j.contents + 1
          }
          found.contents
        }
      }
    }
  if dfs(0) {
    let out = copy(start)
    for i in 0 to k - 1 {
      Belt.Array.forEach(Belt.Array.getExn(Belt.Array.getExn(cands, i), Belt.Array.getExn(assign, i)), ((r, c)) =>
        Belt.Array.setExn(out, idx(p, r, c), Water)
      )
    }
    Belt.Array.forEach(cells, cs =>
      Belt.Array.forEach(cs, ((r, c)) =>
        if Belt.Array.getExn(out, idx(p, r, c)) == Unknown {
          Belt.Array.setExn(out, idx(p, r, c), Air)
        }
      )
    )
    Solved(out)
  } else if gaveUp.contents {
    GaveUp
  } else {
    NoSolution
  }
}

// ---- traced contradiction (for the clearest look-ahead chains) ----------------

// The first broken row/column/aquarium in `b`, as (reason, isRow, lineIndex).
let lineViolation = (p: puzzle, b: board): option<(string, bool, int)> => {
  let res = ref(None)
  let set = v => if res.contents == None { res := Some(v) }
  let r = ref(0)
  while res.contents == None && r.contents < p.rows {
    let row = r.contents
    let cells = Belt.Array.makeBy(p.cols, c => get(p, b, row, c))
    let w = Belt.Array.keep(cells, s => s == Water)->Belt.Array.length
    let u = Belt.Array.keep(cells, s => s == Unknown)->Belt.Array.length
    let clue = Belt.Array.getExn(p.rowClues, row)
    if w > clue {
      set((`row ${Belt.Int.toString(row + 1)} would hold ${Belt.Int.toString(w)} water, more than its clue of ${Belt.Int.toString(clue)}`, true, row))
    } else if w + u < clue {
      set((`row ${Belt.Int.toString(row + 1)} can hold at most ${Belt.Int.toString(w + u)} water but its clue is ${Belt.Int.toString(clue)}`, true, row))
    }
    r := r.contents + 1
  }
  let c = ref(0)
  while res.contents == None && c.contents < p.cols {
    let col = c.contents
    let cells = Belt.Array.makeBy(p.rows, r => get(p, b, r, col))
    let w = Belt.Array.keep(cells, s => s == Water)->Belt.Array.length
    let u = Belt.Array.keep(cells, s => s == Unknown)->Belt.Array.length
    let clue = Belt.Array.getExn(p.colClues, col)
    if w > clue {
      set((`column ${Belt.Int.toString(col + 1)} would hold ${Belt.Int.toString(w)} water, more than its clue of ${Belt.Int.toString(clue)}`, false, col))
    } else if w + u < clue {
      set((`column ${Belt.Int.toString(col + 1)} can hold at most ${Belt.Int.toString(w + u)} water but its clue is ${Belt.Int.toString(clue)}`, false, col))
    }
    c := c.contents + 1
  }
  res.contents
}

// One forced forward inference (gravity, then a completed/forced line), with a sentence and the
// cells it sets. No consistency guard — we WANT to chase the assumption into a contradiction.
let nextInference = (p: puzzle, b: board): option<(array<change>, string)> => {
  let result = ref(None)
  // gravity within each aquarium
  let region = ref(0)
  while result.contents == None && region.contents < regionCount(p) {
    let cells = cellsOfRegion(p, region.contents)
    let waterTop = ref(p.rows)
    let airBottom = ref(-1)
    Belt.Array.forEach(cells, ((r, c)) =>
      switch get(p, b, r, c) {
      | Water => waterTop := Js.Math.min_int(waterTop.contents, r)
      | Air => airBottom := Js.Math.max_int(airBottom.contents, r)
      | Unknown => ()
      }
    )
    let waters = []
    let airs = []
    Belt.Array.forEach(cells, ((r, c)) =>
      if get(p, b, r, c) == Unknown {
        if r >= waterTop.contents {
          Belt.Array.push(waters, {row: r, col: c, state: Water})
        } else if r <= airBottom.contents {
          Belt.Array.push(airs, {row: r, col: c, state: Air})
        }
      }
    )
    if Belt.Array.length(waters) > 0 {
      result := Some((waters, "Water settles to one level, so the rest of that aquarium fills with water."))
    } else if Belt.Array.length(airs) > 0 {
      let above = Belt.Array.length(airs) == 1 ? "the cell above stays" : "the cells above stay"
      result := Some((airs, `Water can't sit above an empty cell, so ${above} empty in that aquarium.`))
    }
    region := region.contents + 1
  }
  // completed / forced lines
  let line = (cells: array<(int, int, cellState)>, clue, label) => {
    let w = Belt.Array.keep(cells, ((_, _, s)) => s == Water)->Belt.Array.length
    let unk = Belt.Array.keep(cells, ((_, _, s)) => s == Unknown)
    if Belt.Array.length(unk) == 0 {
      None
    } else if w == clue {
      Some((
        Belt.Array.map(unk, ((r, c, _)) => {row: r, col: c, state: Air}),
        `${label} now holds all ${Belt.Int.toString(clue)} of its water, so ${Belt.Array.length(unk) == 1 ? "its other cell is" : "its other cells are"} empty.`,
      ))
    } else if clue - w == Belt.Array.length(unk) {
      Some((
        Belt.Array.map(unk, ((r, c, _)) => {row: r, col: c, state: Water}),
        clue - w == 1
          ? `${label} needs 1 more water cell with exactly one cell left, so it fills.`
          : `${label} needs ${plural(clue - w, "more water cell")} with exactly that many cells left, so they fill.`,
      ))
    } else {
      None
    }
  }
  let r = ref(0)
  while result.contents == None && r.contents < p.rows {
    let row = r.contents
    result := line(
      Belt.Array.makeBy(p.cols, c => (row, c, get(p, b, row, c))),
      Belt.Array.getExn(p.rowClues, row),
      `Row ${Belt.Int.toString(row + 1)}`,
    )
    r := r.contents + 1
  }
  let c = ref(0)
  while result.contents == None && c.contents < p.cols {
    let col = c.contents
    result := line(
      Belt.Array.makeBy(p.rows, r => (r, col, get(p, b, r, col))),
      Belt.Array.getExn(p.colClues, col),
      `Column ${Belt.Int.toString(col + 1)}`,
    )
    c := c.contents + 1
  }
  result.contents
}

type chain = {
  // each step: (sentence, forcedWater, forcedAir) — the flags let us drop steps irrelevant to the
  // contradiction (an overflow is caused by water fills, a shortfall by forced empties).
  steps: array<(string, bool, bool)>,
  fills: array<(int, int)>,
  empties: array<(int, int)>,
  reason: string,
  isRow: bool,
  line: int,
}

// Assume `cell = assume`, then propagate gravity + line-completion step by step, recording each
// distinct inference, until a clue breaks. Returns the chain, or None if no contradiction surfaces
// from this (human-style) propagation — those cases fall back to the level-CSP look-ahead.
let explainChain = (p: puzzle, b: board, cell: int, assume: cellState): option<chain> => {
  let trial = copy(b)
  Belt.Array.setExn(trial, cell, assume)
  let steps = []
  let result = ref(None)
  let stuck = ref(false)
  let guard = ref(0)
  while result.contents == None && !stuck.contents && guard.contents < 300 {
    guard := guard.contents + 1
    switch lineViolation(p, trial) {
    | Some((reason, isRow, line)) =>
      let fills = []
      let empties = []
      for i in 0 to cellCount(p) - 1 {
        if i != cell && Belt.Array.getExn(b, i) == Unknown {
          switch Belt.Array.getExn(trial, i) {
          | Water => Belt.Array.push(fills, (i / p.cols, mod(i, p.cols)))
          | Air => Belt.Array.push(empties, (i / p.cols, mod(i, p.cols)))
          | Unknown => ()
          }
        }
      }
      result := Some({steps, fills, empties, reason, isRow, line})
    | None =>
      switch nextInference(p, trial) {
      | Some((changes, text)) =>
        applyChanges(trial, p, changes)
        let hasWater = Belt.Array.some(changes, c => c.state == Water)
        let hasAir = Belt.Array.some(changes, c => c.state == Air)
        if !Belt.Array.some(steps, ((t, _, _)) => t == text) {
          Belt.Array.push(steps, (text, hasWater, hasAir))
        }
      | None => stuck := true
      }
    }
  }
  result.contents
}

// ---- rule 5a: explainable look-ahead via a traced chain (preferred) -----------

// For each undecided cell, see whether assuming the opposite leads — by plain gravity + line
// counting — to a broken clue. Prefer the SHORTEST such chain (fewest steps): these are the
// clearest hints and usually go through completing a full line.
let lookaheadChain = (p: puzzle, b: board): option<deduction> => {
  let best = ref(None) // (cell, forced, chain, steps)
  let consider = (cell, forced, ch: chain) => {
    let cost = Belt.Array.length(ch.steps)
    switch best.contents {
    | Some((_, _, _, bc)) if bc <= cost => ()
    | _ => best := Some((cell, forced, ch, cost))
    }
  }
  let n = cellCount(p)
  for cell in 0 to n - 1 {
    if Belt.Array.getExn(b, cell) == Unknown {
      switch explainChain(p, b, cell, Air) {
      | Some(ch) => consider(cell, Water, ch)
      | None => ()
      }
      switch explainChain(p, b, cell, Water) {
      | Some(ch) => consider(cell, Air, ch)
      | None => ()
      }
    }
  }
  switch best.contents {
  | Some((cell, forced, ch, _)) =>
    let row = cell / p.cols
    let col = mod(cell, p.cols)
    let assumedWord = forced == Water ? "empty" : "water"
    let forcedWord = forced == Water ? "water" : "empty"
    let cellWord = forced == Water ? "blue cell" : "red cell"
    // Narrate only the steps that drive the contradiction: an overflow ("more than its clue") is
    // reached by forcing WATER; a shortfall by forcing cells EMPTY. Dropping the rest removes
    // side-branches like "the cell above stays empty" that don't bear on the broken clue.
    let overflow = Js.String2.includes(ch.reason, "more than")
    let relevant = Belt.Array.keep(ch.steps, ((_, w, a)) => overflow ? w : a)
    let kept = Belt.Array.length(relevant) > 0 ? relevant : ch.steps
    let texts = Belt.Array.map(kept, ((t, _, _)) => t)
    let chainText = Belt.Array.length(texts) > 0 ? " " ++ Js.Array2.joinWith(texts, " ") : ""
    Some({
      changes: [{row, col, state: forced}],
      evidence: [],
      rule: "Look-ahead",
      explanation: `Suppose the ${cellWord} were ${assumedWord}.${chainText} But then ${ch.reason} — which is impossible. So the ${cellWord} must be ${forcedWord}.`,
      detail: Some({fills: ch.fills, empties: ch.empties, violIsRow: ch.isRow, violLine: ch.line}),
    })
  | None => None
  }
}

// ---- rule 5b: explainable look-ahead via level-CSP (fallback) -----------------

// Preferred look-ahead: for an undecided cell, tentatively set one value and run level
// propagation. If that drives a row/column count impossible, we can NAME the contradiction —
// "if this were water, column 3 could reach only 6 but needs 7" — so the hint actually teaches.
let lookaheadExplained = (p: puzzle, b: board): option<deduction> => {
  // Find the undecided cell whose opposite assumption reaches a contradiction in the FEWEST
  // propagation rounds (the clearest, most direct chain). best = (cell, assumed, cost).
  let best = ref(None)
  let consider = (cell, assumed, cost) =>
    switch best.contents {
    | Some((_, _, bc)) if bc <= cost => ()
    | _ => best := Some((cell, assumed, cost))
    }
  let n = cellCount(p)
  for cell in 0 to n - 1 {
    if Belt.Array.getExn(b, cell) == Unknown {
      let tryAssume = assume => {
        let trial = copy(b)
        Belt.Array.setExn(trial, cell, assume)
        let (_, bad, cost) = levelPropagate(p, trial)
        (bad, cost)
      }
      switch tryAssume(Air) {
      | (Some(_), cost) => consider(cell, Air, cost)
      | (None, _) => ()
      }
      switch tryAssume(Water) {
      | (Some(_), cost) => consider(cell, Water, cost)
      | (None, _) => ()
      }
    }
  }
  switch best.contents {
  | Some((cell, assumed, _)) =>
    // Re-run the winning assumption to capture the full consequence trace.
    let trial = copy(b)
    Belt.Array.setExn(trial, cell, assumed)
    let (consequences, bad, _) = levelPropagate(p, trial)
    let row = cell / p.cols
    let col = mod(cell, p.cols)
    let forced = assumed == Water ? Air : Water
    let (reason, isRow, line) = switch bad {
    | Some(t) => t
    | None => ("the puzzle becomes unsolvable", false, -1)
    }
    // Consequence cells (excluding the tested cell itself): blue = would fill, orange = empty.
    let fills = Belt.Array.keepMap(consequences, ch =>
      ch.state == Water ? Some((ch.row, ch.col)) : None
    )
    let empties = Belt.Array.keepMap(consequences, ch =>
      ch.state == Air ? Some((ch.row, ch.col)) : None
    )
    let assumedWord = assumed == Water ? "water" : "empty"
    let forcedWord = forced == Water ? "water" : "empty"
    let cellWord = forced == Water ? "blue cell" : "red cell"
    let consequenceText = switch (Belt.Array.length(fills), Belt.Array.length(empties)) {
    | (0, 0) => ""
    | (_, 0) => " Following the level rule, the purple cells would all have to be water."
    | (0, _) => " To keep the counts, the cells outlined in orange would all be forced empty."
    | (_, _) =>
      " Following the level rule, the purple cells would fill with water and the orange cells would be forced empty."
    }
    Some({
      changes: [{row, col, state: forced}],
      evidence: [],
      rule: "Look-ahead",
      explanation: `Suppose the ${cellWord} were ${assumedWord}.${consequenceText} But then ${reason} — which is impossible. So the ${cellWord} must be ${forcedWord}.`,
      detail: Some({fills, empties, violIsRow: isRow, violLine: line}),
    })
  | None => None
  }
}

// ---- rule 6: deep look-ahead (complete-solver fallback) -----------------------

// Last resort for positions where no contradiction surfaces from propagation: find one full
// solution, then for each undecided cell test the opposite via the complete solver. Honest that
// it's trial reasoning with no single-clue shortcut.
let lookaheadDeep = (p: puzzle, b: board): option<deduction> =>
  switch solveComplete(p, b) {
  | Solved(sol) =>
    let result = ref(None)
    let i = ref(0)
    let n = cellCount(p)
    while result.contents == None && i.contents < n {
      let cell = i.contents
      if Belt.Array.getExn(b, cell) == Unknown {
        let v = Belt.Array.getExn(sol, cell)
        let opp = copy(b)
        Belt.Array.setExn(opp, cell, v == Water ? Air : Water)
        switch solveComplete(p, opp) {
        | NoSolution =>
          let row = cell / p.cols
          let col = mod(cell, p.cols)
          let word = v == Water ? "empty" : "water"
          let mine = v == Water ? "water" : "empty"
          let cellWord = v == Water ? "blue cell" : "red cell"
          result := Some({
            changes: [{row, col, state: v}],
            evidence: [],
            rule: "Look-ahead (trial)",
            explanation: `No single clue settles the ${cellWord} directly. But making it ${word} and exhaustively trying to finish the grid always fails — every valid completion has ${mine} here. So the ${cellWord} must be ${mine}.`,
            detail: None,
          })
        | Solved(_) | GaveUp => ()
        }
      }
      i := i.contents + 1
    }
    result.contents
  | NoSolution | GaveUp => None
  }

// ---- public API ---------------------------------------------------------------

// The current marks can't be completed into ANY valid solution (e.g. a crossed cell makes a
// column unable to reach its clue). Returns a human reason plus the broken clue line so the UI
// can warn instead of emitting a misleading deduction. NOT used by `solve`, which assumes a
// solvable puzzle — this is only for the interactive hint, where bad input (a mis-read mark or
// clue, or a hand-made/edited board) is possible.
let conflict = (p: puzzle, b: board): option<(string, bool, int)> =>
  switch levelPropagate(p, b) {
  | (_, Some(reason), _) => Some(reason)
  | _ => None
  }

// The next single deductive step: forward pure-logic rules, then explainable look-ahead
// (names the contradiction), then deep look-ahead as a last resort.
let nextStep = (p: puzzle, b: board): option<deduction> =>
  switch noBacktrackStep(p, b) {
  | Some(_) as d => d
  | None =>
    switch lookaheadChain(p, b) {
    | Some(_) as d => d
    | None =>
      switch lookaheadExplained(p, b) {
      | Some(_) as d => d
      | None => lookaheadDeep(p, b)
      }
    }
  }

// Solve as far as logic allows, returning the final board (used by tests).
let solve = (p: puzzle, start: board): board => {
  let b = copy(start)
  let continue = ref(true)
  while continue.contents {
    switch nextStep(p, b) {
    | Some(d) => applyChanges(b, p, d.changes)
    | None => continue := false
    }
  }
  b
}
