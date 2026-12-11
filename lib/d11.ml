(* line parse *)

type expr =
  | Add of int
  (* acc + n *)
  | SubFrom of int (* n - acc *)

type cond =
  | Always
  | Lt of int
  (* if acc < n *)
  | Gt of int (* if acc > n *)

type stmt = { expr : expr; cond : cond }

let parse_expr = function
  | [ "acc"; "+"; n ] -> Add (int_of_string n)
  | [ n; "-"; "acc" ] -> SubFrom (int_of_string n)
  | tokens -> failwith ("Invalid expression: " ^ String.concat " " tokens)

let parse_cond = function
  | [] -> Always
  | [ "if"; "acc"; "<"; n ] -> Lt (int_of_string n)
  | [ "if"; "acc"; ">"; n ] -> Gt (int_of_string n)
  | tokens -> failwith ("Invalid condition: " ^ String.concat " " tokens)

let parse_line line =
  match String.split_on_char ' ' (String.trim line) with
  | "acc" :: "=" :: e1 :: e2 :: e3 :: rest ->
      { expr = parse_expr [ e1; e2; e3 ]; cond = parse_cond rest }
  | _ -> failwith ("Invalid line: " ^ line)

(* form to lambda *)

let form_to_lambda ({ expr; cond } : stmt) =
  let condf a =
    match cond with Always -> true | Lt z -> a < z | Gt z -> a > z
  in
  let exprf a = match expr with Add z -> z + a | SubFrom z -> z - a in
  fun a -> if condf a then exprf a else a

(* part one *)

let reduce seed fs = List.fold_left (fun acc f -> f acc) seed fs

let p1 filename =
  filename |> Common.slurp_lines |> List.map parse_line
  |> List.map form_to_lambda |> reduce 2026

(* part two *)

let interval_sort is = List.sort_uniq compare is

let interval_merge is =
  let sorted = interval_sort is in
  let rec helper xs =
    match xs with
    | (x0, x1) :: (x2, x3) :: rest when x2 <= x1 + 1 ->
        helper ((x0, max x1 x3) :: rest)
    | p :: rest -> p :: helper rest
    | [] -> []
  in
  helper sorted

let interval_intersect (x0, x1) (y0, y1) =
  let lo = max x0 y0 and hi = min x1 y1 in
  if lo <= hi then [ (lo, hi) ] else []

let preimage ({ expr; cond } : stmt) is =
  let preimage_interval (x0, x1) =
    match expr with
    | Add z -> [ (x0 - z, x1 - z) ]
    | SubFrom z -> [ (z - x1, z - x0) ]
  in
  match cond with
  | Always -> List.concat_map preimage_interval is |> interval_merge
  | Lt k ->
      let expr_pairs =
        is
        |> List.concat_map preimage_interval
        |> List.concat_map (fun pair ->
            interval_intersect pair (min_int, k - 1))
      in
      let unchanged_pairs =
        List.concat_map (fun pair -> interval_intersect pair (k, max_int)) is
      in
      interval_merge (expr_pairs @ unchanged_pairs)
  | Gt k ->
      let expr_pairs =
        is
        |> List.concat_map preimage_interval
        |> List.concat_map (fun pair ->
            interval_intersect pair (k + 1, max_int))
      in
      let unchanged_pairs =
        List.concat_map (fun pair -> interval_intersect pair (min_int, k)) is
      in
      interval_merge (expr_pairs @ unchanged_pairs)

let p2 filename =
  let intervals =
    List.fold_right preimage
      (Common.slurp_lines filename |> List.map parse_line)
      [ (2026, 2026) ]
  in
  List.fold_left (fun total (x0, x1) -> total + x1 - x0 + 1) 0 intervals
