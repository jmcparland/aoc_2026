let check start len expected =
  let actual = Aoc26.D08.extract { seed = "abcde"; start; len } in
  if actual <> expected then
    failwith
      (Printf.sprintf "extract at %d: expected %S, got %S" start expected actual)

let () =
  check 0 5 "abcde";
  check 1 5 "abcde";
  check 5 7 "eacbedc";
  check 6 6 "acbedc";
  let actual = Aoc26.D08.extract Aoc26.D08.test1 in
  let expected = Aoc26.D08.p1 Aoc26.D08.test1 in
  if expected <> "dceacbed" || actual <> expected then
    failwith (Printf.sprintf "test1: p1 returned %S, extract returned %S" expected actual)
