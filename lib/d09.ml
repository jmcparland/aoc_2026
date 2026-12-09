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

module SymSet = Set.Make (struct
  type t = symbol

  let compare = compare
end)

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

type grid_t = { rows : int; cols : int; grid : symbol array array }

(* fetching from grid *)

let get (g : grid_t) r c =
  if r < 0 || r >= g.rows || c < 0 || c >= g.cols then Block else g.grid.(r).(c)

let above g r c = get g (r - 1) c
let below g r c = get g (r + 1) c
let left g r c = get g r (c - 1)
let right g r c = get g r (c + 1)

(* rules *)

(*
A symbol at r c can be:




*)

let can_be g r c s =
  let s' = get g r c in
  if s' <> Unknown then false
  else
    match s with
    (*  Vertical if (r,c) is Unknown AND:
    Above not in Blocked, Horizontal, BottomLeft, BottomRight
    Below not in Blocked, Horizontal, TopLeft, TopRight
    Left is not Horizontal, BottomLeft, TopLeft
    Right is not Horizontal, TopRight, BottomRight *)
    | Vertical ->
        (not
           (SymSet.mem (above g r c)
              (SymSet.of_list [ Block; Horizontal; BottomLeft; BottomRight ])))
        && (not
              (SymSet.mem (below g r c)
                 (SymSet.of_list [ Block; Horizontal; TopLeft; TopRight ])))
        && (not
              (SymSet.mem (left g r c)
                 (SymSet.of_list [ Horizontal; BottomLeft; TopLeft ])))
        && not
             (SymSet.mem (right g r c)
                (SymSet.of_list [ Horizontal; TopRight; BottomRight ]))
    (* Horizontal if (r,c) is Unknown AND:
    Above not in Vertical, TopLeft, TopRight
    Below not in Vertical, BottomLeft, BottomRight
    Left not in Blocked, Vertical, TopRight, BottomRight
    Right not in Blocked, Vertical, TopLeft, TopRight *)
    | Horizontal ->
        (not
           (SymSet.mem (above g r c)
              (SymSet.of_list [ Vertical; TopLeft; TopRight ])))
        && (not
              (SymSet.mem (below g r c)
                 (SymSet.of_list [ Vertical; BottomLeft; BottomRight ])))
        && (not
              (SymSet.mem (left g r c)
                 (SymSet.of_list [ Block; Vertical; TopRight; BottomRight ])))
        && not
             (SymSet.mem (right g r c)
                (SymSet.of_list [ Block; Vertical; TopLeft; BottomLeft ]))
    (* TopLeft if (r,c) is Unknown AND:
    Left not in Horizontal, TopLeft, BottomLeft
    Right not in Blocked, Vertical, TopLeft, BottomLeft
    Above not in Vertical, TopLeft, TopRight
    Below not in Blocked, Horizontal, TopLeft, TopRight *)
    | TopLeft ->
        (not
           (SymSet.mem (above g r c)
              (SymSet.of_list [ Vertical; TopLeft; TopRight ])))
        && (not
              (SymSet.mem (below g r c)
                 (SymSet.of_list [ Vertical; BottomLeft; BottomRight ])))
        && (not
              (SymSet.mem (left g r c)
                 (SymSet.of_list [ Block; Vertical; TopRight; BottomRight ])))
        && not
             (SymSet.mem (right g r c)
                (SymSet.of_list [ Block; Vertical; TopLeft; BottomLeft ]))
    (* TopRight
       Right not in Horizontal, TopRight, BottomRight
    Left not in Blocked, Vertical, TopRight, BottomRight
    Above not in Vertical, TopLeft, TopRight
    Below not in Blocked, Horizontal, TopLeft, TopRight *)
    | TopRight ->
        (not
           (SymSet.mem (above g r c)
              (SymSet.of_list [ Vertical; TopLeft; TopRight ])))
        && (not
              (SymSet.mem (below g r c)
                 (SymSet.of_list [ Vertical; BottomLeft; BottomRight ])))
        && (not
              (SymSet.mem (left g r c)
                 (SymSet.of_list [ Block; Vertical; TopRight; BottomRight ])))
        && not
             (SymSet.mem (right g r c)
                (SymSet.of_list [ Block; Vertical; TopLeft; BottomLeft ]))
    (* BottomLeft
    Above not in Blocked, Horizontal, BottomLeft, BottomRight
    Below not in Vertical, BottomLeft, BottomRight
    Left not in Horizontal, TopLeft, BottomLeft
    Right not in Blocked, Vertical, TopLeft, BottomLeft *)
    | BottomLeft ->
        (not
           (SymSet.mem (above g r c)
              (SymSet.of_list [ Vertical; TopLeft; TopRight ])))
        && (not
              (SymSet.mem (below g r c)
                 (SymSet.of_list [ Vertical; BottomLeft; BottomRight ])))
        && (not
              (SymSet.mem (left g r c)
                 (SymSet.of_list [ Block; Vertical; TopRight; BottomRight ])))
        && not
             (SymSet.mem (right g r c)
                (SymSet.of_list [ Block; Vertical; TopLeft; BottomLeft ]))
    (* BottomRight
       Above not in Blocked, Horizontal, BottomLeft, BottomRight
       Below not in Vertical, BottomLeft, BottomRight
       Left not in Blocked, Vertical, TopRight, BottomRight
       Right not in Horizontal, TopRight, BottomRight *)
    | BottomRight ->
        (not
           (SymSet.mem (above g r c)
              (SymSet.of_list [ Vertical; TopLeft; TopRight ])))
        && (not
              (SymSet.mem (below g r c)
                 (SymSet.of_list [ Vertical; BottomLeft; BottomRight ])))
        && (not
              (SymSet.mem (left g r c)
                 (SymSet.of_list [ Block; Vertical; TopRight; BottomRight ])))
        && not
             (SymSet.mem (right g r c)
                (SymSet.of_list [ Block; Vertical; TopLeft; BottomLeft ]))
    | _ -> false

(* file work *)

let ingest filename = Common.slurp_lines filename |> List.filter (( <> ) "")

let meta lines =
  let y = List.length lines in
  let x = lines |> List.hd |> String.length in
  let m = Array.make_matrix y x Unknown in
  List.iteri
    (fun j row_str ->
      let cs = String.to_seq row_str in
      Seq.iteri (fun i c -> m.(j).(i) <- char_to_symbol c) cs)
    lines;

  { rows = y; cols = x; grid = m }
