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
