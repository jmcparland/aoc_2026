(** FOUNDATIONS **)

(* list of puzzle lines from input lines *)
let puzzle_spliter lines =
  let rec line_loop remaining_items current_puzzle puzzles =
    match remaining_items with
    | [] -> List.rev (List.rev current_puzzle :: puzzles)
    | "" :: rest -> line_loop rest [] (List.rev current_puzzle :: puzzles)
    | item :: rest -> line_loop rest (item :: current_puzzle) puzzles
  in
  line_loop lines [] []

(* extract column indices of '#' in a row string *)
let cols_from_row_str row_str =
  let rec cols idx acc =
    match String.index_from_opt row_str idx '#' with
    | None -> List.rev acc
    | Some col -> cols (col + 1) (col :: acc)
  in
  cols 0 []

(* extract full coordinates of '#' in a puzzle text *)
let puzzle_coords puzzle_lines =
  List.mapi
    (fun row_idx row ->
      List.map (fun col -> (row_idx, col)) (cols_from_row_str row))
    puzzle_lines
  |> List.flatten

(* module for point operations, necessary for creating the set lookup *)
module Point = struct
  type t = int * int

  let compare = compare
  let equal = ( = )
end

module PointSet = Set.Make (Point)

type puzzle = { size : int; coords : Point.t list; lu : PointSet.t }

(** PART ONE **)

(* convert a list of row strings into a puzzle record *)
let puzzle_of_lines row_strs =
  let coords = puzzle_coords row_strs in
  let point_set = PointSet.of_list coords in
  { size = List.length row_strs; coords; lu = point_set }

(* count the number of ordinary boxes in a puzzle *)
let count_boxes puzzle =
  let count_from (x, y) =
    let delta_max = min (puzzle.size - 1 - x) (puzzle.size - 1 - y) in
    let rec check delta acc =
      if delta = 0 then acc
      else if
        PointSet.mem (x + delta, y + delta) puzzle.lu
        && PointSet.mem (x + delta, y) puzzle.lu
        && PointSet.mem (x, y + delta) puzzle.lu
      then check (delta - 1) (acc + 1)
      else check (delta - 1) acc
    in
    check delta_max 0
  in
  List.fold_left (fun acc coord -> acc + count_from coord) 0 puzzle.coords

(** PART ONE WORKFLOW **)
let d3p1 file_name =
  Common.slurp_lines file_name
  |> puzzle_spliter |> List.map puzzle_of_lines |> List.map count_boxes

(** PART TWO **)

(* given top-left point, a list of possible second points that are to the right and below it *)
let possibles p w = List.filter (fun w' -> w < w') p.coords

(* construct the third and fourt points and check if they exist in the puzzle *)
let check_rotsq p ((x0, y0) : Point.t) ((x1, y1) : Point.t) =
  let dx = x1 - x0 and dy = y1 - y0 in
  let x2 = x0 - dy and y2 = y0 + dx in
  let x3 = x1 - dy and y3 = y1 + dx in
  if PointSet.mem (x2, y2) p.lu && PointSet.mem (x3, y3) p.lu then
    Some ((x0, y0), (x1, y1), (x2, y2), (x3, y3))
  else None

(* find all rotated squares in a puzzle (produces a dup of each) *)
let find_rotsq p =
  List.concat_map
    (fun w -> List.filter_map (check_rotsq p w) (possibles p w))
    p.coords

(* PART TWO WORKFLOW *)
let d3p2 file_name =
  Common.slurp_lines file_name
  |> puzzle_spliter |> List.map puzzle_of_lines |> List.map find_rotsq
  |> List.map List.length
  |> List.map (fun n -> n / 2)

  (* For point p, consider all points q > p.
     With ordinary (x,y) tuple ordering, that's everything to the right
     and directly below. Construct u and v to complete the square and
     check if they're in the set. Since it's fast enough, no need for
     bounds checking on the constructed points or filtering that each
     square will appear twice -- just tally all and divide by two. *)

