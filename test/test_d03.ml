let show_ints values =
  "[" ^ String.concat "; " (List.map string_of_int values) ^ "]"

let () =
  let expected = [ 1; 1; 1; 1; 6; 6; 5; 196 ] in
  let actual = Aoc26.D03.d3p2 "../data/03-rot.txt" in
  if actual <> expected then
    failwith
      (Printf.sprintf "D03.d3p2: expected %s, got %s" (show_ints expected)
         (show_ints actual));

  let expected = [ 1; 1; 1; 1; 2; 2; 2; 2; 5; 30 ] in
  let actual = Aoc26.D03.d3p1 "../data/03-test.txt" in
  if actual <> expected then
    failwith
      (Printf.sprintf "D03.d3p1: expected %s, got %s" (show_ints expected)
         (show_ints actual))
