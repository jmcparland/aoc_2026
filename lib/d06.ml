module ISet = Set.Make (Int)
module IMap = Map.Make (Int)

(** FILE INGEST -> PUZZLE STRUCTURE **)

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

(* CONNECTIVITY GRAPH *)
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

(* The graph must describe a square with odd side size 
*)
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

(* Used in walking the diagonal from corner to center *)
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

(* P1: Find the ID of the center node *)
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

(** PUZZLE TWO PRELIMINARIES *)

(* taxicab distance in graph *)
let distance_from puzzle p0 p1 =
  let rec loop n visited latest =
    if ISet.mem p1 latest then Some n
    else
      let visited = ISet.union visited latest in
      let latest =
        ISet.fold
          (fun node acc ->
            match IMap.find_opt node puzzle.map with
            | None -> acc
            | Some neighbors -> ISet.union acc neighbors)
          latest ISet.empty
      in
      let latest = ISet.diff latest visited in
      if ISet.is_empty latest then None else loop (n + 1) visited latest
  in
  loop 0 ISet.empty (ISet.singleton p0)

(* 
  Previously found the corners. We need them "sorted":
   Start with an arbitrary corner, follow with two adjacent,
   and finish with the opposite corner.
   (Two adjacents will serve as an arbitrary first orienting of the graph.)
*)
let sorted_corners puzzle =
  match puzzle.corners with
  | [] -> None
  | c0 :: others ->
      (* there will be two equidistant to c0 and one further away *)
      let distances =
        List.map (fun c -> (c, (distance_from puzzle c0) c)) others
      in
      (* [(c, d option)] -> (c, d) list *)
      let ordered =
        List.filter_map (fun (c, d) -> Option.map (fun d -> (c, d)) d) distances
        |> List.sort (fun (_, d0) (_, d1) -> compare d0 d1)
        |> List.map fst
      in
      Some (c0 :: ordered)

(* GEOMETRY -> LINEAR ALGEBRA
	x0 = ( d0 - d1 + e ) / 2
	y0 = ( d0 + d1 - e ) / 2
	x1 = e - x0
*)

(* Relative coordinate of point *)
let coord puzzle bottom_left bottom_right p =
  let ( let* ) = Option.bind in
  (* let base_length = 2 * Option.get puzzle.midpoint in *)
  let* base_length = is_square puzzle.map in
  let base_length = base_length - 1 in
  let* d0 = distance_from puzzle bottom_left p in
  let* d1 = distance_from puzzle bottom_right p in
  let x = (d0 - d1 + base_length) / 2 in
  let y = (d0 + d1 - base_length) / 2 in
  Some (x, y)

(* Group generic transformations of a square *)
module Orient = struct
  let rotate side (x, y) = (side - 1 - y, x)
  let flip side (x, y) = (side - 1 - x, y)
  let compose f g x = f (g x)
  let rotate2 side = compose (rotate side) (rotate side)
  let rotate3 side = compose (rotate side) (rotate2 side)

  (* dihedral group D4 has 8 symmetries *)

  let transforms side =
    [
      Fun.id;
      rotate side;
      rotate2 side;
      rotate3 side;
      flip side;
      compose (rotate side) (flip side);
      compose (rotate2 side) (flip side);
      compose (rotate3 side) (flip side);
    ]

  (* translation *)
  let calculate_translate (x0, y0) (x1, y1) = (x1 - x0, y1 - y0)
  let translate (dx, dy) (x, y) = (x + dx, y + dy)
end

(** SLOG-OUT PART TWO W/O ELEGANCE **)

(* this is absolutely messy with unnecessary option handling... *)
let p2 file_name =
  let ( let* ) = Option.bind in

  (* start with a puzzle struct *)
  let puzzle = initialize file_name in
  let* side = is_square puzzle.map in

  (* two adjacent corners as anchor points *)
  let* corners = sorted_corners puzzle in
  let bottom_left = List.nth corners 0 in
  let bottom_right = List.nth corners 1 in

  (* ids of interest *)
  let ids = [ 1; 2; 3; 2026 ] in
  let pinned_positions =
    [ (* 1 *) (47, 30); (* 2 *) (29, 59); (* 3 *) (56, 35) ]
  in

  let start_locations =
    (* [(4, 13); (33, 31); (9, 4)] *)
    List.map (coord puzzle bottom_left bottom_right) ids |> List.map Option.get
  in

  (* for each rotation (8), a row of the four points rotated *)
  let rotations =
    List.map (fun f -> List.map f start_locations) (Orient.transforms side)
  in

  (* calculate translation that makes ID 1 work, then apply to all in rotated *)
  let translations =
    List.map
      (fun rotation ->
        (* use point 1 as the anchor *)
        let anchor = List.hd rotation in
        let target = List.hd pinned_positions in
        let translation = Orient.calculate_translate anchor target in
        List.map (Orient.translate translation) rotation)
      rotations
  in

  (* if the translation is on target for IDs 1, 2, and 3, keep it *)
  let matching =
    List.filter
      (fun translation -> List.take 3 translation = pinned_positions)
      translations
  in

  (* ensure solution is unique *)
  match matching with
  | [ translation ] ->
      (* return the location of ID 2026 after rotation and translation *)
      Some (List.nth translation 3)
  | _ -> None
