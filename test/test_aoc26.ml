let d2p1_cases =
  [ ("obbvb", 16); ("roygbv", 11); ("vbgyor", 30); ("vvvvvv", 35) ]

let () =
  List.iter
    (fun (program_string, expected) ->
      let actual = Aoc26.D02.d2p1 program_string in
      if actual <> expected then
        failwith
          (Printf.sprintf "d2p1 %S: expected %d, got %d" program_string expected
             actual))
    d2p1_cases