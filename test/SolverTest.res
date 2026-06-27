// Headless solver tests. Run via `npm test` (node executes the compiled JS).
open Puzzle

exception TestFailed(string)

let check = (name: string, cond: bool): unit => {
  Js.log((cond ? "  ok   " : "  FAIL ") ++ name)
  if !cond {
    raise(TestFailed(name))
  }
}

// Build a puzzle from an ASCII region map (one char per cell, equal-length rows).
// Each distinct char becomes an aquarium id, in order of first appearance.
let puzzleFromRegions = (rows: array<string>, rowClues, colClues): puzzle => {
  let nRows = Belt.Array.length(rows)
  let nCols = Js.String.length(Belt.Array.getExn(rows, 0))
  let ids = Belt.HashMap.String.make(~hintSize=16)
  let next = ref(0)
  let regionOf = Belt.Array.make(nRows * nCols, 0)
  for r in 0 to nRows - 1 {
    for c in 0 to nCols - 1 {
      let ch = Js.String.charAt(c, Belt.Array.getExn(rows, r))
      let id = switch Belt.HashMap.String.get(ids, ch) {
      | Some(id) => id
      | None =>
        let id = next.contents
        Belt.HashMap.String.set(ids, ch, id)
        next := id + 1
        id
      }
      Belt.Array.setExn(regionOf, r * nCols + c, id)
    }
  }
  {rows: nRows, cols: nCols, regionOf, rowClues, colClues}
}

// Expected solution from 'W' (water) / '.' (air) rows.
let boardFromSolution = (rows: array<string>): board => {
  let nCols = Js.String.length(Belt.Array.getExn(rows, 0))
  let b = Belt.Array.make(Belt.Array.length(rows) * nCols, Unknown)
  Belt.Array.forEachWithIndex(rows, (r, line) =>
    for c in 0 to nCols - 1 {
      let s = Js.String.charAt(c, line) == "W" ? Water : Air
      Belt.Array.setExn(b, r * nCols + c, s)
    }
  )
  b
}

let boardEq = (a: board, b: board): bool => a == b

// ---- puzzle 1: solvable by line counting alone --------------------------------
let p1 = puzzleFromRegions(["AAB", "ABB", "CCB"], [0, 3, 3], [2, 2, 2])
let expected1 = boardFromSolution(["...", "WWW", "WWW"])
let solved1 = Solver.solve(p1, emptyBoard(p1))
check("puzzle 1 fully solved", isSolved(p1, solved1))
check("puzzle 1 matches expected solution", boardEq(solved1, expected1))

// ---- puzzle 2: needs gravity + column reasoning -------------------------------
// Solution chosen first, clues derived from it.
//   region map        solution
//   A A A             . . .
//   B B C             W W .
//   B C C             W W W
let p2 = puzzleFromRegions(["AAA", "BBC", "BCC"], [0, 2, 3], [2, 2, 1])
let expected2 = boardFromSolution(["...", "WW.", "WWW"])
let solved2 = Solver.solve(p2, emptyBoard(p2))
check("puzzle 2 fully solved", isSolved(p2, solved2))
check("puzzle 2 matches expected solution", boardEq(solved2, expected2))

// ---- nextStep sanity: every emitted change targets an Unknown cell ------------
let b3 = emptyBoard(p2)
let stepValid = switch Solver.nextStep(p2, b3) {
| Some(d) =>
  Belt.Array.every(d.changes, c => get(p2, b3, c.row, c.col) == Unknown) &&
    Belt.Array.length(d.changes) > 0
| None => false
}
check("nextStep returns a non-empty step touching only unknown cells", stepValid)

// ---- puzzle 3: real-scale 10x10 (same as the parser fixture) ------------------
let p3 = puzzleFromRegions(
  [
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
  [0, 5, 3, 6, 10, 5, 10, 3, 6, 10],
  [6, 6, 6, 4, 4, 4, 4, 8, 8, 8],
)
let expected3 = boardFromSolution([
  "..........",
  "WWWWW.....",
  ".......WWW",
  "WWW....WWW",
  "WWWWWWWWWW",
  ".....WWWWW",
  "WWWWWWWWWW",
  ".......WWW",
  "WWW....WWW",
  "WWWWWWWWWW",
])
// This larger puzzle isn't necessarily uniquely solvable by single-cell logic, so we assert
// soundness at scale instead: every cell the solver decides agrees with the true solution,
// and the result stays consistent. (The smaller puzzles above cover full-solve correctness.)
let solved3 = Solver.solve(p3, emptyBoard(p3))
let noWrongCell = ref(true)
Belt.Array.forEachWithIndex(solved3, (i, s) =>
  if s != Unknown && s != Belt.Array.getExn(expected3, i) {
    noWrongCell := false
  }
)
let decided = Belt.Array.keep(solved3, s => s != Unknown)->Belt.Array.length
Js.log("  info  10x10 decided " ++ Belt.Int.toString(decided) ++ "/100 cells by pure logic")
check("puzzle 3 (10x10) never contradicts the solution", noWrongCell.contents)
check("puzzle 3 (10x10) stays consistent", Solver.consistent(p3, solved3))

// ---- puzzle 4: needs per-aquarium level elimination, solvable by PURE logic --
// Two vertical aquariums (columns). Column 0's clue (1) leaves only one feasible water level
// for aquarium A — a deduction gravity/line-counting/subset-sum cannot make on their own.
let solvePure = (p, start) => {
  let b = copy(start)
  let continue = ref(true)
  while continue.contents {
    switch Solver.noBacktrackStep(p, b) {
    | Some(d) => Solver.applyChanges(b, p, d.changes)
    | None => continue := false
    }
  }
  b
}
let p4 = puzzleFromRegions(["AB", "AB", "AB"], [0, 1, 2], [1, 2])
let solved4 = solvePure(p4, emptyBoard(p4))
check("puzzle 4 solved WITHOUT backtracking (level rule)", isSolved(p4, solved4))
check("puzzle 4 matches expected solution", boardEq(solved4, boardFromSolution(["..", ".W", "WW"])))

// ---- puzzle 5: a real puzzle (parsed from test/fixtures/puzzle2.png) that forward logic
// cannot crack — it requires single-cell look-ahead. Must still solve fully and uniquely.
let boardFromGivens = (rows: array<string>): board => {
  let nCols = Js.String.length(Belt.Array.getExn(rows, 0))
  Belt.Array.makeBy(Belt.Array.length(rows) * nCols, k => {
    switch Js.String.charAt(mod(k, nCols), Belt.Array.getExn(rows, k / nCols)) {
    | "W" => Water
    | "X" => Air
    | _ => Unknown
    }
  })
}
let p5 = puzzleFromRegions(
  [
    "ABBCDEEEFG", "ABCCDEFFFG", "HHCIDDJKKL", "HMMIIJJJLL", "HNNNNOOPQL",
    "HRSNNNNPQL", "RRSNNTUUVW", "XRYYYTZZVW", "aRbbbcddee", "affgggggee",
  ],
  [4, 4, 1, 5, 3, 9, 5, 5, 8, 5],
  [5, 4, 7, 5, 5, 6, 5, 4, 4, 4],
)
let p5start = boardFromGivens([
  "....X.....", "....X.....", "XX..XX.XX.", "..........", ".XXXX.....",
  "...WWWW...", "...WW.....", "..........", "..WWW.....", "..........",
])
let p5solved = Solver.solve(p5, p5start)
check("puzzle 5 (real, needs look-ahead) fully solved", isSolved(p5, p5solved))
check(
  "puzzle 5 matches the unique solution",
  boardEq(
    p5solved,
    boardFromSolution([
      "WWW......W", "WW...W...W", "..W.......", "...WWWWW..", ".....WW.W.",
      "W.WWWWWWWW", "..WWW.WW..", "..WWWW..W.", "WWWWWWWW..", "WWW.....WW",
    ]),
  ),
)

// ============================================================================
// Hint coverage: every rule and its wording variants. Each rule function is called
// directly on a minimal puzzle so the assertion is isolated from rule ordering.
// ============================================================================

// Sorted "row,col=W/X" signature of a deduction's changes, for exact comparison.
let sig = (d: Solver.deduction): string => {
  let parts = Belt.Array.map(d.changes, c =>
    Belt.Int.toString(c.row) ++ "," ++ Belt.Int.toString(c.col) ++ "=" ++ (c.state == Water ? "W" : "X")
  )
  Js.Array2.joinWith(Belt.SortArray.stableSortBy(parts, (a, b) => a < b ? -1 : a > b ? 1 : 0), " ")
}

// Assert a deduction fired with the expected rule, an explanation containing `phrase`, and
// (when `expSig` is non-empty) exactly those changes.
let hint = (name, d: option<Solver.deduction>, rule, phrase, expSig) =>
  switch d {
  | None => check(name ++ ": fired", false)
  | Some(x) =>
    check(name ++ " [rule " ++ x.rule ++ "]", x.rule == rule)
    check(name ++ " [explains: " ++ phrase ++ "]", Js.String2.includes(x.explanation, phrase))
    if expSig != "" {
      check(name ++ " [changes " ++ sig(x) ++ "]", sig(x) == expSig)
    }
  }

// ---- rule 1: Aquarium level (water level within one aquarium) ------------------
hint("AL water same-level", Solver.aquariumLevel(
  puzzleFromRegions(["AA", "BB"], [2, 0], [1, 1]), boardFromGivens(["W.", ".."])),
  "Aquarium level", "already water at this level", "0,1=W")
hint("AL water same-level (plural)", Solver.aquariumLevel(
  puzzleFromRegions(["AAA", "BBB"], [3, 0], [1, 1, 1]), boardFromGivens(["W..", "..."])),
  "Aquarium level", "these cells are water too", "0,1=W 0,2=W")
hint("AL water above", Solver.aquariumLevel(
  puzzleFromRegions(["AB", "AB", "AB"], [1, 1, 1], [3, 0]), boardFromGivens(["W.", "..", ".."])),
  "Aquarium level", "holds water above", "1,0=W")
hint("AL air same-level (plural)", Solver.aquariumLevel(
  puzzleFromRegions(["AAA", "BBB"], [0, 3], [1, 1, 1]), boardFromGivens(["X..", "..."])),
  "Aquarium level", "these cells are empty too", "0,1=X 0,2=X")
hint("AL air below (singular)", Solver.aquariumLevel(
  puzzleFromRegions(["AB", "AB", "AB"], [0, 0, 0], [0, 2]), boardFromGivens(["..", "..", "X."])),
  "Aquarium level", "empty cell below", "1,0=X")

// ---- rule 2: line counting (Line full / Line forced) --------------------------
hint("LC line full (plural clue)", Solver.lineCounting(
  puzzleFromRegions(["AAB", "AAB"], [2, 2], [1, 1, 0]), boardFromGivens(["WW.", "..."])),
  "Line full", "its 2 water cells", "0,2=X")
hint("LC line full (singular clue)", Solver.lineCounting(
  puzzleFromRegions(["AB", "AB"], [1, 2], [1, 1]), boardFromGivens(["W.", ".."])),
  "Line full", "its 1 water cell", "0,1=X")
hint("LC line forced (plural)", Solver.lineCounting(
  puzzleFromRegions(["AAA", "BBB"], [3, 0], [1, 1, 1]), emptyBoard(puzzleFromRegions(["AAA", "BBB"], [3, 0], [1, 1, 1]))),
  "Line forced", "needs 3 more water cells", "0,0=W 0,1=W 0,2=W")
hint("LC line forced (singular)", Solver.lineCounting(
  puzzleFromRegions(["ABC", "ABC"], [1, 1], [0, 0, 1]), boardFromGivens(["XX.", "..."])),
  "Line forced", "so it is water", "0,2=W")

// ---- rule 3: Row aquarium fit (subset-sum) ------------------------------------
hint("RF too-wide (single)", Solver.rowSubsetSum(
  puzzleFromRegions(["AAABCD", "EEEFGH"], [2, 3], [1, 1, 1, 1, 1, 1]),
  emptyBoard(puzzleFromRegions(["AAABCD", "EEEFGH"], [2, 3], [1, 1, 1, 1, 1, 1]))),
  "Row aquarium fit", "the red aquarium is 3 wide", "0,0=X 0,1=X 0,2=X")
hint("RF too-wide (plural)", Solver.rowSubsetSum(
  puzzleFromRegions(["AAABBBCDE", "FFFFFFFFF"], [2, 9], [1, 1, 1, 1, 1, 1, 1, 1, 1]),
  emptyBoard(puzzleFromRegions(["AAABBBCDE", "FFFFFFFFF"], [2, 9], [1, 1, 1, 1, 1, 1, 1, 1, 1]))),
  "Row aquarium fit", "each red aquarium is wider than that (widths 3, 3)", "0,0=X 0,1=X 0,2=X 0,3=X 0,4=X 0,5=X")
hint("RF subset-sum forced water", Solver.rowSubsetSum(
  puzzleFromRegions(["AAABCD", "EEEFGH"], [4, 3], [1, 1, 1, 1, 1, 1]),
  emptyBoard(puzzleFromRegions(["AAABCD", "EEEFGH"], [4, 3], [1, 1, 1, 1, 1, 1]))),
  "Row aquarium fit", "blue cells must be water", "0,0=W 0,1=W 0,2=W")
hint("RF subset-sum + known water + singular cell", Solver.rowSubsetSum(
  puzzleFromRegions(["ABBBC", "DDDDD"], [2, 5], [1, 1, 1, 1, 1]), boardFromGivens(["W....", "....."])),
  "Row aquarium fit", "already water, leaving 1 to place", "0,1=X 0,2=X 0,3=X 0,4=W")

// ---- rule 4: Aquarium level elimination (binding line) ------------------------
hint("AE water binding column", Solver.aquariumLevels(
  puzzleFromRegions(["AB", "AB", "CB"], [1, 1, 2], [2, 2]),
  emptyBoard(puzzleFromRegions(["AB", "AB", "CB"], [1, 1, 2], [2, 2]))),
  "Aquarium level", "Column 1 can't reach its 2 water cells unless this aquarium fills at least 1 row", "1,0=W")
hint("AE air binding column", Solver.aquariumLevels(
  puzzleFromRegions(["AB", "AB", "AB"], [1, 1, 1], [1, 2]), boardFromGivens(["..", "..", "W."])),
  "Aquarium level", "Column 1 would exceed its 1 water cell if this aquarium rose any higher", "0,0=X 1,0=X")

// ---- reconstructed real puzzle (parse1 clues+regions): drives look-ahead -------
let recReg = [
  "AAABBBCCDD", "EEAAABFFGG", "HHHHHIIIGG", "JJJJKKKLLM", "NOPQQRKKSM",
  "NOPPTRUUSS", "VWWPTTXYYS", "VWWZZXXY[[", "V\\]ZZX^_``", "V\\]]ZZ^_aa",
]
let recP = puzzleFromRegions(recReg, [7, 6, 3, 6, 5, 6, 4, 3, 4, 8], [3, 5, 3, 6, 5, 5, 5, 7, 6, 7])

// ---- every rule must also FIRE on the real reconstructed puzzle ----------------
// Solve it from empty, recording the first explanation seen for each rule (splitting the two
// distinct rules that share the "Aquarium level" label by their wording). Then assert each rule
// actually surfaced — so the rules aren't just unit-tested in isolation but exercised end-to-end.
let seen = Belt.HashMap.String.make(~hintSize=16)
let rb = copy(emptyBoard(recP))
let go = ref(true)
while go.contents {
  switch Solver.nextStep(recP, rb) {
  | Some(d) =>
    let key =
      d.rule == "Aquarium level"
        ? Js.String2.includes(d.explanation, "can't reach") ||
            Js.String2.includes(d.explanation, "would exceed")
            ? "Aquarium level (elimination)"
            : "Aquarium level (water level)"
        : d.rule
    if !Belt.HashMap.String.has(seen, key) {
      Belt.HashMap.String.set(seen, key, d.explanation)
    }
    Solver.applyChanges(rb, recP, d.changes)
  | None => go := false
  }
}
// `phrase` "" only asserts the rule fired (exact wording is covered by the direct tests above);
// for look-ahead (which has no direct test) we also pin its reason text.
let real = (key, phrase) =>
  switch Belt.HashMap.String.get(seen, key) {
  | Some(expl) => check("real puzzle fires " ++ key, phrase == "" || Js.String2.includes(expl, phrase))
  | None => check("real puzzle fires " ++ key, false)
  }
real("Row aquarium fit", "")
real("Aquarium level (water level)", "")
real("Aquarium level (elimination)", "")
real("Line full", "")
real("Line forced", "")
real("Look-ahead", "which is impossible")
real("Look-ahead (trial)", "exhaustively trying to finish the grid")

// ---- rule 8: No valid solution (conflict) — the inconsistent parse1 marks ------
let recMarks = boardFromGivens([
  "......WWWW", "..........", "XXXXXWWWXX", "WWWWXXXWWX", "......XX.X",
  "..........", "..........", "..........", "..........", "..........",
])
check(
  "conflict detected on impossible marks",
  switch Solver.conflict(recP, recMarks) {
  | Some(_) => true
  | None => false
  },
)
check("conflict silent on a solvable board", Solver.conflict(recP, emptyBoard(recP)) == None)

Js.log("All solver tests passed.")
