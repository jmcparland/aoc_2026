(*
X is at 123,456 means that location X is at coordinates 123,456.
Y is -2,+8 from X means that location Y's coordinates can be found by starting at location X and then going -2,+8 from there. (So, if X were at 123,456, then Y would be at 121,464.)
Z is between X and Y means that location Z is exactly halfway between locations X and Y. (So, if X were at 123,456 and Y were at 121,464, then Z would be at 122,460.)
*)

(* FOUNDATION *)

module Point = struct
  type t = int * int

  let midpoint (x1, y1) (x2, y2) = ((x1 + x2) / 2, (y1 + y2) / 2)
  let add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
  let subtract (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)

  let extend p q =
    let delta = subtract q p in
    [ (subtract p delta, p, q, add q delta) ]
end

type knowledge =
  | Fixed of string * Point.t
  | Relative of string * Point.t * string
  | Order of string * string * string

module KMap = Map.Make (String)

(* INGEST -> PUZZLE *)

let line_to_knowledge line =
  let words = String.split_on_char ' ' line in
  let unrecognized () =
    Printf.printf "Unrecognized line format: %s\n" line;
    None
  in
  match words with
  | [ x; "is"; "at"; coords ] ->
      let coords = String.split_on_char ',' coords in
      let x = int_of_string (List.nth coords 0) in
      let y = int_of_string (List.nth coords 1) in
      Some (Fixed (List.nth words 0, (x, y)))
  | [ y; "is"; dxdy; "from"; x ] -> (
      match String.split_on_char ',' dxdy with
      | [ dx; dy ] ->
          Some (Relative (x, (int_of_string dx, int_of_string dy), y))
      | _ -> unrecognized ())
  | [ z; "is"; "between"; x; "and"; y ] ->
      Some (Order (x, z, y)) (* Some (Between (z, x, y)) *)
  | _ -> unrecognized ()

let ingest filename =
  Common.slurp_lines filename |> List.filter_map line_to_knowledge

let knowledge_to_references ks =
  List.fold_left
    (fun map k ->
      match k with
      | Fixed (x, _) -> KMap.add x [] map
      | Relative (x, _, y) ->
          map
          |> KMap.update x (function
            | None -> Some [ y ]
            | Some refs -> Some (y :: refs))
          |> KMap.update y (function
            | None -> Some [ x ]
            | Some refs -> Some (x :: refs))
      | Order (x, z, y) ->
          map
          |> KMap.update x (function
            | None -> Some [ z; y ]
            | Some refs -> Some (z :: y :: refs))
          |> KMap.update z (function
            | None -> Some [ x; y ]
            | Some refs -> Some (x :: y :: refs))
          |> KMap.update y (function
            | None -> Some [ x; z ]
            | Some refs -> Some (x :: z :: refs)))
    KMap.empty ks
