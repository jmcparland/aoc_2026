let () =
  let filename = Filename.temp_file "aoc26-d01-" ".txt" in
  let channel = open_out filename in
  output_string channel "1\n2\n2\n3\n3\n3\n4\n4\n4\n4\n";
  close_out channel;
  Fun.protect
    ~finally:(fun () -> Sys.remove filename)
    (fun () ->
      let check part expected actual =
        if actual <> expected then
          failwith
            (Printf.sprintf "%s: expected %d, got %d" part expected actual)
      in
      check "D01.d1p1" 24 (Aoc26.D01.d1p1 filename);
      check "D01.d1p2" 6 (Aoc26.D01.d1p2 filename))
