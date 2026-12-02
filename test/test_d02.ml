let d2p1_cases =
  [ ("obbvb", 16); ("roygbv", 11); ("vbgyor", 30); ("vvvvvv", 35) ]

let d2p2_cases =
  [
    ("rybryb", 32);
    ("vrvbvg", 33);
    ("groovyyoyo", 55);
    ("roygbvroygbvroygbv", 103);
  ]

let check part run cases =
  List.iter
    (fun (program_string, expected) ->
      let actual = run program_string in
      if actual <> expected then
        failwith
          (Printf.sprintf "%s %S: expected %d, got %d" part program_string
             expected actual))
    cases

let () =
  check "D02.d2p1" Aoc26.D02.d2p1 d2p1_cases;
  check "D02.d2p2" Aoc26.D02.d2p2 d2p2_cases
