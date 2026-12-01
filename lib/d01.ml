module IM = Map.Make (Int)

let add_elt map key =
  IM.update key (function None -> Some 1 | Some v -> Some (v + 1)) map

let top n map =
  map |> IM.bindings
  |> List.sort (fun (_, a) (_, b) -> compare b a)
  |> List.take n

let bottom n map =
  map |> IM.bindings
  |> List.sort (fun (_, a) (_, b) -> compare a b)
  |> List.take n

let d1p1 file_name =
  let counts = IM.empty in
  Common.slurp_lines file_name
  |> List.map int_of_string
  |> List.fold_left add_elt counts
  |> top 3
  |> List.fold_left (fun acc (value, _) -> acc * value) 1

let d1p2 file_name =
  let counts = IM.empty in
  Common.slurp_lines file_name
  |> List.map int_of_string
  |> List.fold_left add_elt counts
  |> bottom 3
  |> List.fold_left (fun acc (value, _) -> acc * value) 1
