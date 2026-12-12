(* foundation *)

module Point = struct
  type t = int * int

  let compare = compare
end

(* module PointMap = Map.Make (Point)
module PointSet = Set.Make (Point) *)

type puzzle = {
  robots : Point.t list;
  shelters : Point.t list;
  points : Point.t list;
  neighbor_map : Point.t -> Point.t list;
  success_p : Point.t -> bool;
}

(* from file to list of puzzle groups *)

let puzzle_groups_from_file filename =
  let lines = Common.slurp_lines filename in
  let rec split_into_puzzle_groups acc ls =
    match ls with
    | [] -> [ List.rev acc ]
    | "" :: rest -> List.rev acc :: split_into_puzzle_groups [] rest
    | line :: rest -> split_into_puzzle_groups (line :: acc) rest
  in
  split_into_puzzle_groups [] lines

(* from puzzle group to puzzle record *)

(* for dfs, define functions for neighbors and success *)

let neighbor_list points =
  let neighbors (r, c) =
    [ (r - 1, c); (r + 1, c); (r, c - 1); (r, c + 1) ]
    |> List.filter (fun p -> List.mem p points)
  in
  neighbors

let success_p shelter_list p = List.mem p shelter_list

let puzzle_from_puzzle_group puzzle_group =
  let pc_list =
    List.mapi
      (fun row line ->
        String.to_seqi line
        |> Seq.filter_map (fun (col, cell) ->
            match cell with '#' -> None | _ -> Some ((row, col), cell))
        |> List.of_seq)
      puzzle_group
    |> List.concat (* |> PointMap.of_list *)
  in
  let robots = pc_list |> List.filter (fun (_, c) -> c = '@') |> List.map fst in
  let shelters =
    pc_list |> List.filter (fun (_, c) -> c = 'S') |> List.map fst
  in
  let points = pc_list |> List.map fst in
  let neighbor_map = neighbor_list points in
  let success_p = success_p shelters in
  { robots; shelters; points; neighbor_map; success_p }

(* dfs returning the full path, if any *)
let dfs neighbor_map success_p start =
  let rec f visited p =
    let new_visited = p :: visited in
    if success_p p then Some new_visited
    else
      let neighbors =
        p |> neighbor_map |> List.filter (fun n -> not (List.mem n new_visited))
      in
      List.find_map (f new_visited) neighbors
  in
  f [] start

let p1_score_one puzzle =
  let sols =
    List.map (dfs puzzle.neighbor_map puzzle.success_p) puzzle.robots
  in
  let scores =
    List.filter_map (Option.map (fun x -> -1 + List.length x)) sols
  in
  List.fold_left ( + ) 0 scores

let solve_many score_f puzzles =
  puzzles |> List.map score_f |> List.fold_left (fun acc x -> acc * x) 1

let p1 filename =
  filename |> puzzle_groups_from_file
  |> List.map puzzle_from_puzzle_group
  |> solve_many p1_score_one

(* test & prod *)
let ft = "data/d10-test.txt"
let fp = "data/d10.txt"
