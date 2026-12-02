(** BASICS *)

let clist = [ ('r', 0); ('o', 1); ('y', 2); ('g', 3); ('b', 4); ('v', 5) ]

let dist c0 c1 =
  let i0 = List.assoc c0 clist and i1 = List.assoc c1 clist in
  match i1 - i0 with 0 -> 6 | x when x > 0 -> x | x -> 6 + x

let program s = String.to_seq s |> List.of_seq

(** PART 1 *)

let d2p1 program_string =
  let stations = program program_string in

  let rec tally current_station remaining_stations distance =
    match remaining_stations with
    | [] -> distance
    | next_station :: rest ->
        tally next_station rest (distance + dist current_station next_station)
  in
  tally 'r' stations 0

(** PART 2 *)

let furthest_from_station options station =
  let idx = List.assoc station clist in
  let before, after = List.partition (fun (_, i) -> i < idx) clist in
  let rotated = after @ before in
  List.hd rotated :: List.rev (List.tl rotated)
  |> List.map fst
  |> List.filter (fun c -> List.mem c options)

module CM = Map.Make (Char)

let histogrmam prog =
  List.fold_left
    (fun acc c ->
      CM.update c (function None -> Some 1 | Some n -> Some (n + 1)) acc)
    CM.empty (program prog)

let rec d2_solve station hist tally =
  let options = CM.bindings hist |> List.map fst in
  match furthest_from_station options station with
  | [] -> tally
  | next_station :: _ ->
      let count = CM.find next_station hist in
      let hist = CM.remove next_station hist in
      let tally =
        tally + dist station next_station
        + ((count - 1) * dist next_station next_station)
      in
      d2_solve next_station hist tally

let d2p2 prog = d2_solve 'r' (histogrmam prog) 0
