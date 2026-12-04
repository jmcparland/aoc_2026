(** Strategy: Wrap the string around a circle with n bins, tracking the
    designated representative for each bin. If there is a conflict, abort. *)

let clock str n =
  let representatives = Array.make n '?' in
  let len = String.length str in
  let rec loop idx =
    if idx >= len then Some representatives
    else
      let c = str.[idx] in
      if c = '?' then loop (idx + 1)
      else
        let j = idx mod n in
        match representatives.(j) with
        | '?' ->
            representatives.(j) <- c;
            loop (idx + 1)
        | r when r = c -> loop (idx + 1)
        | _ -> None (* ABORT! *)
  in
  loop 0

let first_consistent str =
  let rec loop n =
    match clock str n with Some _ -> n | None -> loop (n + 1)
  in
  loop 1

let p1 file_name =
  Common.slurp_lines file_name
  |> List.map first_consistent |> List.fold_left ( + ) 0

let p2 file_name =
  Common.slurp_lines file_name |> String.concat "" |> first_consistent
