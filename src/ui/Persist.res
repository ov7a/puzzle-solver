// Save/restore the whole solving session so a page reload picks up exactly where the user
// left off. We store only primitives (ints/strings/arrays) so the JSON round-trip is trivial
// and independent of how ReScript happens to represent variants.

open Puzzle

let key = "aquarium-session-v1"

let stateToInt = (s: cellState): int =>
  switch s {
  | Water => 0
  | Air => 1
  | Unknown => 2
  }
let intToState = (i: int): cellState =>
  switch i {
  | 0 => Water
  | 1 => Air
  | _ => Unknown
  }

// Flat, JSON-friendly snapshot. Field names are preserved verbatim by the compiler, so this
// record serialises directly to a plain object.
type stored = {
  imageDataUrl: string,
  rows: int,
  cols: int,
  regionOf: array<int>,
  rowClues: array<int>,
  colClues: array<int>,
  cells: array<int>,
  xs: array<int>,
  ys: array<int>,
}

let stringify: stored => string = %raw(`function(o){ return JSON.stringify(o); }`)
let parse: string => stored = %raw(`function(s){ return JSON.parse(s); }`)

let save = (s: stored): unit => Browser.saveItem(key, stringify(s))

let load = (): option<stored> =>
  switch Js.Nullable.toOption(Browser.loadItem(key)) {
  | None => None
  | Some(json) =>
    switch Js.Json.parseExn(json) {
    | _ => Some(parse(json))
    | exception _ => None
    }
  }
