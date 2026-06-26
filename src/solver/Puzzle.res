// Core puzzle types, shared by solver, parser and UI.
// This module is PURE: no DOM, no pixels — just the logical description of a board.

type cellState =
  | Water
  | Air // a crossed / explicitly-empty cell
  | Unknown

// A puzzle's fixed description: shape, the aquarium each cell belongs to, and the edge clues.
// `regionOf` and the board are stored as flat row-major arrays of length rows*cols.
type puzzle = {
  rows: int,
  cols: int,
  regionOf: array<int>, // aquarium id per cell
  rowClues: array<int>, // filled-cell count per row (left edge)
  colClues: array<int>, // filled-cell count per column (top edge)
}

// Mutable solving state, kept separate from the immutable `puzzle` description.
type board = array<cellState>

let idx = (p: puzzle, row: int, col: int): int => row * p.cols + col

let get = (p: puzzle, b: board, row: int, col: int): cellState =>
  Belt.Array.getExn(b, idx(p, row, col))

let regionAt = (p: puzzle, row: int, col: int): int => Belt.Array.getExn(p.regionOf, idx(p, row, col))

let emptyBoard = (p: puzzle): board => Belt.Array.make(p.rows * p.cols, Unknown)

let copy = (b: board): board => Belt.Array.copy(b)

let cellCount = (p: puzzle): int => p.rows * p.cols

let regionCount = (p: puzzle): int =>
  Belt.Array.reduce(p.regionOf, 0, (mx, id) => mx > id ? mx : id) + 1

// Iterate the (row, col) of every cell belonging to `region`.
let cellsOfRegion = (p: puzzle, region: int): array<(int, int)> => {
  let acc = []
  for row in 0 to p.rows - 1 {
    for col in 0 to p.cols - 1 {
      if regionAt(p, row, col) == region {
        Belt.Array.push(acc, (row, col))
      }
    }
  }
  acc
}

let isSolved = (_p: puzzle, b: board): bool =>
  Belt.Array.every(b, s => s != Unknown)
