module ISet = Set.Make (Int)
module IMap = Map.Make (Int)

let line_to_list line =
  line
  |> String.map (fun c -> if c = '-' || c = ',' then ' ' else c)
  |> String.split_on_char ' '
  |> List.filter (fun s -> s <> "")
  |> List.map int_of_string

let list_to_pairs is =
  let hub = List.hd is in
  let spokes = List.tl is in
  List.concat_map (fun spoke -> [ (hub, spoke); (spoke, hub) ]) spokes

let pairs_to_map pairs =
  List.fold_left
    (fun map (src, dst) ->
      let neighbors =
        match IMap.find_opt src map with
        | Some neighbors -> neighbors
        | None -> ISet.empty
      in
      IMap.add src (ISet.add dst neighbors) map)
    IMap.empty pairs

let file_to_map filename =
  Common.slurp_lines filename
  |> List.map line_to_list
  |> List.concat_map list_to_pairs
  |> pairs_to_map

let corners map =
  IMap.fold
    (fun node neighbors acc ->
      if ISet.cardinal neighbors = 2 then node :: acc else acc)
    map []

(* let edges map =
  IMap.fold
    (fun node neighbors acc ->
      if ISet.cardinal neighbors = 3 then node :: acc else acc)
    map [] *)

let is_square map =
  let node_count = IMap.cardinal map in
  if node_count < 0 then None
  else
    let root = node_count |> float_of_int |> Float.sqrt |> int_of_float in
    if root * root = node_count then Some root else None

let midpoint size = if size > 0 && size mod 2 = 1 then Some (size / 2) else None

type puzzle = {
  file_name : string;
  map : ISet.t IMap.t;
  corners : int list;
  midpoint : int option;
}

let initialize file_name =
  let map = file_to_map file_name in
  {
    file_name;
    map;
    corners = corners map;
    midpoint =
      (let ( let* ) = Option.bind in
       let* size = is_square map in
       midpoint size);
  }

let next_corner map corner purged =
  let purged = ISet.add corner purged in
  let neighbors = IMap.find corner map in
  let candidates = ISet.diff neighbors purged in
  let candidate_centers =
    match ISet.choose_opt candidates with
    | None -> ISet.empty
    | Some first ->
        ISet.fold
          (fun node result ->
            ISet.inter result (ISet.diff (IMap.find node map) purged))
          (ISet.remove first candidates)
          (ISet.diff (IMap.find first map) purged)
  in
  let purged = ISet.union purged candidates in
  (candidate_centers, purged)

let center puzzle =
  match puzzle.midpoint with
  | None -> None
  | Some steps -> (
      let rec find_center n m c p =
        if n = 0 then Some c
        else
          let new_corners, new_purged = next_corner puzzle.map c p in
          match ISet.choose_opt new_corners with
          | None -> None
          | Some next_corner -> find_center (n - 1) m next_corner new_purged
      in
      match puzzle.corners with
      | [] -> None
      | corner :: _ -> find_center steps puzzle.midpoint corner ISet.empty)

let p1 file_name =
  let puzzle = initialize file_name in
  center puzzle
