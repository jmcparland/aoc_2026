let clist = [ ('r', 0); ('o', 1); ('y', 2); ('g', 3); ('b', 4); ('v', 5) ]

let dist c0 c1 =
  let i0 = List.assoc c0 clist and i1 = List.assoc c1 clist in
  match i1 - i0 with 0 -> 6 | x when x > 0 -> x | x -> 6 + x

let program s = String.to_seq s |> List.of_seq

let d2p1 program_string =
  let stations = program program_string in

  let rec tally current_station remaining_stations distance =
    match remaining_stations with
    | [] -> distance
    | next_station :: rest ->
        tally next_station rest (distance + dist current_station next_station)
  in
  tally 'r' stations 0
