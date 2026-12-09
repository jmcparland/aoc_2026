(** file -> puzzle *)

type grid_t = char array array
type puzzle = { rows : int; cols : int; grid : grid_t }

let ingest filename = Common.slurp_lines filename |> List.filter (( <> ) "")

let meta lines =
  let y = List.length lines in
  let x = lines |> List.hd |> String.length in
  let m = Array.make_matrix y x ' ' in
  List.iteri
    (fun j row_str ->
      let cs = String.to_seq row_str in
      Seq.iteri (fun i c -> m.(j).(i) <- c) cs)
    lines;

  { rows = y; cols = x; grid = m }
