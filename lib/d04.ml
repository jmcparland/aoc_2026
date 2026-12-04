(** Strategy: Wrap the string around a circle with n bins. If any bin contains
    more than one color, it's overconstrained. Find the first n such that no bin
    is overconstrained. *)

let clock str n =
  let arr = Array.of_seq (String.to_seq str) in
  let observed = Array.make n [] in
  Array.iteri (fun i c -> observed.(i mod n) <- c :: observed.(i mod n)) arr;
  observed

let is_overconstrained obs_list =
  obs_list
  |> List.filter (( <> ) '?')
  |> List.sort_uniq Char.compare
  |> List.length > 1

let is_consistent str n =
  clock str n
  |> Array.for_all (fun obs_list -> not (is_overconstrained obs_list))

let first_consistent str =
  let rec loop n = if is_consistent str n then n else loop (n + 1) in
  loop 1

let p1 file_name =
  Common.slurp_lines file_name
  |> List.map first_consistent |> List.fold_left ( + ) 0

let p2 file_name =
  Common.slurp_lines file_name |> String.concat "" |> first_consistent
