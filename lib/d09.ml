(** file -> puzzle *)

type symbol =
  | Block
  | Horizontal
  | Vertical
  | TopLeft
  | TopRight
  | BottomLeft
  | BottomRight
  | Unknown

let symbol_check =
  [ Block; Horizontal; Vertical; TopLeft; TopRight; BottomLeft; BottomRight ]

let char_to_symbol c =
  match c with
  | '#' -> Block
  | '.' -> Unknown
  | '|' -> Vertical
  | '-' -> Horizontal
  | 'F' -> TopLeft
  | '7' -> TopRight
  | 'L' -> BottomLeft
  | 'J' -> BottomRight
  | x -> failwith (Printf.sprintf "Failed to parse '%c'" x)

let symbol_to_char s =
  match s with
  | Block -> '#'
  | Unknown -> '.'
  | Vertical -> '|'
  | Horizontal -> '-'
  | TopLeft -> 'F'
  | TopRight -> '7'
  | BottomLeft -> 'L'
  | BottomRight -> 'J'

let symbol_score s =
  match s with
  | Vertical -> 2
  | Horizontal -> 3
  | TopLeft -> 5
  | TopRight -> 7
  | BottomLeft -> 11
  | BottomRight -> 13
  | _ -> 0

type 't grid_t = { rows : int; cols : int; grid : 't array array }

(* fetching from grid *)

let get (g : 't grid_t) r c =
  if r < 0 || r >= g.rows || c < 0 || c >= g.cols then Block else g.grid.(r).(c)

let above g r c = get g (r - 1) c
let below g r c = get g (r + 1) c
let left g r c = get g r (c - 1)
let right g r c = get g r (c + 1)

(* rules *)

let can_be g r c s =
  let s' = get g r c in
  if s' <> Unknown then false
  else
    let above_s = above g r c in
    let below_s = below g r c in
    let left_s = left g r c in
    let right_s = right g r c in
    match s with
    | Vertical ->
        (not (List.mem above_s [ Block; Horizontal; BottomLeft; BottomRight ]))
        && (not (List.mem below_s [ Block; Horizontal; TopLeft; TopRight ]))
        && (not (List.mem left_s [ Horizontal; BottomLeft; TopLeft ]))
        && not (List.mem right_s [ Horizontal; TopRight; BottomRight ])
    | Horizontal ->
        (not (List.mem above_s [ Vertical; TopLeft; TopRight ]))
        && (not (List.mem below_s [ Vertical; BottomLeft; BottomRight ]))
        && (not (List.mem left_s [ Block; Vertical; TopRight; BottomRight ]))
        && not (List.mem right_s [ Block; Vertical; TopLeft; BottomLeft ])
    | TopLeft ->
        (not (List.mem above_s [ Vertical; TopLeft; TopRight ]))
        && (not (List.mem below_s [ Block; Horizontal; TopLeft; TopRight ]))
        && (not (List.mem left_s [ Horizontal; TopLeft; BottomLeft ]))
        && not (List.mem right_s [ Block; Vertical; TopLeft; BottomLeft ])
    | TopRight ->
        (not (List.mem above_s [ Vertical; TopLeft; TopRight ]))
        && (not (List.mem below_s [ Block; Horizontal; TopRight; TopLeft ]))
        && (not (List.mem left_s [ Block; Vertical; TopRight; BottomRight ]))
        && not (List.mem right_s [ Horizontal; TopRight; BottomRight ])
    | BottomLeft ->
        (not (List.mem above_s [ Block; Horizontal; BottomLeft; BottomRight ]))
        && (not (List.mem below_s [ Vertical; BottomLeft; BottomRight ]))
        && (not (List.mem left_s [ Horizontal; TopLeft; BottomLeft ]))
        && not (List.mem right_s [ Block; Vertical; TopLeft; BottomLeft ])
    | BottomRight ->
        (not (List.mem above_s [ Block; Horizontal; BottomLeft; BottomRight ]))
        && (not (List.mem below_s [ Vertical; BottomLeft; BottomRight ]))
        && (not (List.mem left_s [ Block; Vertical; TopRight; BottomRight ]))
        && not (List.mem right_s [ Horizontal; TopRight; BottomRight ])
    | _ -> false

let allowable_symbols g r c =
  [ Block; Vertical; Horizontal; TopLeft; TopRight; BottomLeft; BottomRight ]
  |> List.filter (fun s -> can_be g r c s)

(* file work *)

let ingest filename = Common.slurp_lines filename |> List.filter (( <> ) "")

let lines_to_grid lines =
  let y = List.length lines in
  let x = lines |> List.hd |> String.length in
  let m = Array.make_matrix y x Unknown in
  List.iteri
    (fun j row_str ->
      let cs = String.to_seq row_str in
      Seq.iteri (fun i c -> m.(j).(i) <- char_to_symbol c) cs)
    lines;

  { rows = y; cols = x; grid = m }

let rec improve g rounds =
  let changed = ref false in
  for r = 0 to g.rows - 1 do
    for c = 0 to g.cols - 1 do
      let allowable = allowable_symbols g r c in
      if List.length allowable = 1 then (
        g.grid.(r).(c) <- List.hd allowable;
        changed := true)
    done
  done;
  if not !changed then rounds else improve g (rounds + 1)

let score g =
  let s = ref 0 in
  for r = 0 to g.rows - 1 do
    for c = 0 to g.cols - 1 do
      s := !s + ((1 + r + (1000 * c)) * symbol_score g.grid.(r).(c))
    done
  done;
  !s

let p1 filename =
  let lines = ingest filename in
  let grid = lines_to_grid lines in
  let _ = improve grid 0 in
  score grid

let display g =
  let unknowns = ref 0 in
  Printf.printf "Displaying grid:\n";
  for r = 0 to g.rows - 1 do
    for c = 0 to g.cols - 1 do
      if g.grid.(r).(c) = Unknown then incr unknowns;
      print_char (symbol_to_char g.grid.(r).(c))
    done;
    print_newline ()
  done;
  Printf.printf "Unknowns: %d\n" !unknowns

(*
  Order directions for checking neighbors.
  Pick a known symbol as a starting point.
  Follow the path (by priority direction) until encounter an Unknown OR the starting point again.
    If starting point again AND path length is count of all points, stop -- puzzle solved.
    Otherwise, 
      Select the next allowable option by priority.
      Improve the map. If an inconsistency is detected, backtrack immediately.
      Backtrack to the previous decision and try the next available option.
  From available options, pick one by priority.

*)
