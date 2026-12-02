(** BASICS *)

let color_clock = [ ('r', 0); ('o', 1); ('y', 2); ('g', 3); ('b', 4); ('v', 5) ]

let dist c0 c1 =
  let i0 = List.assoc c0 color_clock and i1 = List.assoc c1 color_clock in
  match i1 - i0 with 0 -> 6 | x when x > 0 -> x | x -> 6 + x

let program_from_string s = String.to_seq s |> List.of_seq

(** PART 1 *)

let d2p1 program_string =
  let stations = program_from_string program_string in

  let rec tally current_station remaining_stations acc_dist =
    match remaining_stations with
    | [] -> acc_dist
    | next_station :: rest ->
        tally next_station rest (acc_dist + dist current_station next_station)
  in
  tally 'r' stations 0

(** PART 2 *)

let prioritized_next_stations from_station given_options =
  (* rotate color_clock so from_station is first *)
  let idx = List.assoc from_station color_clock in
  let before, after = List.partition (fun (_, i) -> i < idx) color_clock in
  let rotated = after @ before in
  (* reverse the tail, so the farthest stations are first *)
  let prioritized = List.hd rotated :: List.rev (List.tl rotated) in
  (* just the colors and filter to given options *)
  prioritized |> List.map fst |> List.filter (fun c -> List.mem c given_options)

(* histogram using color char -> count int *)
module CM = Map.Make (Char)

let histogrmam program_string =
  List.fold_left
    (fun acc c ->
      CM.update c (function None -> Some 1 | Some n -> Some (n + 1)) acc)
    CM.empty
    (program_from_string program_string)

(* recursively choose the next station color and update the tally *)
let rec p2_solve station hist_remaining acc_dist =
  (* start with station choices from inventory *)
  let available = CM.bindings hist_remaining |> List.map fst in
  match prioritized_next_stations station available with
  | [] -> acc_dist (* stopping condition: no stations remain *)
  | next_station :: _ ->
      (* step to next color then stay on that color *)
      let count = CM.find next_station hist_remaining in
      let acc_dist =
        acc_dist + dist station next_station
        + ((count - 1) * dist next_station next_station)
      in
      let hist_remaining = CM.remove next_station hist_remaining in
      p2_solve next_station hist_remaining acc_dist

let d2p2 program_string = p2_solve 'r' (histogrmam program_string) 0
