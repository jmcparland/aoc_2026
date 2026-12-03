(* ingest list of puzzles *)
let rec puzzle_spliter remaining_items current_puzzle puzzles =
  match remaining_items with
  | [] -> List.rev (List.rev current_puzzle :: puzzles)
  | "" :: rest -> puzzle_spliter rest [] (List.rev current_puzzle :: puzzles)
  | item :: rest -> puzzle_spliter rest (item :: current_puzzle) puzzles

let cols_from_row_str row_str =
  let rec cols idx acc =
    match String.index_from_opt row_str idx '#' with
    | None -> List.rev acc
    | Some col -> cols (col + 1) (col :: acc)
  in
  cols 0 []

let puzzle_coords puzzle =
  List.mapi
    (fun row_idx row ->
      List.map (fun col -> (row_idx, col)) (cols_from_row_str row))
    puzzle
  |> List.flatten

module Point = struct
  type t = int * int

  (* let compare (x0, y0) (x1, y1) =
    let dx = x1 - x0 and dy = y1 - y0 in
    if dx = 0 && dy = 0 then 0 else if dx > 0 && dy >= 0 then 1 else -1 *)
  let compare = compare
  let equal = ( = )
end

module PointSet = Set.Make (Point)

type puzzle = { size : int; coords : Point.t list; lu : PointSet.t }

let pz row_strs =
  let coords = puzzle_coords row_strs in
  let point_set = PointSet.of_list coords in
  { size = List.length row_strs; coords; lu = point_set }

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

let d3p1 file_name =
  puzzle_spliter (Common.slurp_lines file_name) [] []
  |> List.map pz |> List.map count_boxes

(** PART 2*)

let possibles p w = List.filter (fun w' -> w < w') p.coords

let check_rotsq p ((x0, y0) : Point.t) ((x1, y1) : Point.t) =
  let dx = x1 - x0 and dy = y1 - y0 in
  let x2 = x0 - dy and y2 = y0 + dx in
  let x3 = x1 - dy and y3 = y1 + dx in
  if PointSet.mem (x2, y2) p.lu && PointSet.mem (x3, y3) p.lu then
    Some ((x0, y0), (x1, y1), (x2, y2), (x3, y3))
  else None

let find_rotsq p =
  List.concat_map
    (fun w -> List.filter_map (check_rotsq p w) (possibles p w))
    p.coords

let d3p2 file_name =
  puzzle_spliter (Common.slurp_lines file_name) [] []
  |> List.map pz |> List.map find_rotsq |> List.map List.length
  |> List.map (fun n -> n / 2)
