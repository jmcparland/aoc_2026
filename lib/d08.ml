type p1_t = { seed : string; start : int; len : int }

let test1 = { seed = "abcde"; start = 60; len = 8 }

(* naive implementation *)
let p1 p =
  let cs = List.of_seq (String.to_seq p.seed) in
  let rec step i acc =
    if List.length acc > p.start + p.len then acc
    else
      let adjusted = List.drop (i - 1) acc in
      let first_i = List.take i adjusted in
      let res = acc @ List.rev first_i in
      Printf.printf "Step %d: %s\n" i
        (String.concat "" (List.map (String.make 1) res));
      step (i + 1) res
  in
  step 1 cs
  |> List.drop (p.start - 1)
  |> List.take p.len
  |> List.map (String.make 1)
  |> String.concat ""

(* PART TWO *)

let find_base_index_in_seed seed_len idx =
  if idx < seed_len then idx
  else
    let rec find n i =
      let previous_length = (n - 1) * n / 2 in
      let block_start = seed_len + previous_length in
      let block_end = block_start + n in
      if i < block_end then
        let offset = i - block_start in
        (* reflect*)
        let source_index = (2 * n) - 2 - offset in
        if source_index < seed_len then source_index else find 1 source_index
      else find (n + 1) i
    in
    find 1 idx

let p2 p =
  let seed_len = String.length p.seed in
  let rec aux acc i =
    if List.length acc >= p.len then acc
    else
      let iter = find_base_index_in_seed seed_len i in
      let c =
        if iter < seed_len then p.seed.[iter]
        else failwith "String index too high. How?"
      in
      aux (acc @ [ c ]) (i + 1)
  in
  (* Match p1's List.drop behavior for positions at or before the first letter. *)
  aux [] (if p.start <= 1 then 0 else p.start - 1)
  |> List.map (String.make 1)
  |> String.concat ""
