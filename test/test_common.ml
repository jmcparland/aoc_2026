let () =
  let filename = Filename.temp_file "aoc26-common-" ".txt" in
  let channel = open_out filename in
  output_string channel "first\nsecond\n";
  close_out channel;
  Fun.protect
    ~finally:(fun () -> Sys.remove filename)
    (fun () ->
      let actual = Aoc26.Common.slurp_lines filename in
      if actual <> [ "first"; "second" ] then
        failwith "Common.slurp_lines returned unexpected lines")
