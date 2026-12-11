(* line parse *)

type expr =
  | Add of int
  (* acc + n *)
  | SubFrom of int (* n - acc *)

type cond =
  | Always
  | Lt of int
  (* if acc < n *)
  | Gt of int (* if acc > n *)

type stmt = { expr : expr; cond : cond }

let parse_expr = function
  | [ "acc"; "+"; n ] -> Add (int_of_string n)
  | [ n; "-"; "acc" ] -> SubFrom (int_of_string n)
  | tokens -> failwith ("Invalid expression: " ^ String.concat " " tokens)

let parse_cond = function
  | [] -> Always
  | [ "if"; "acc"; "<"; n ] -> Lt (int_of_string n)
  | [ "if"; "acc"; ">"; n ] -> Gt (int_of_string n)
  | tokens -> failwith ("Invalid condition: " ^ String.concat " " tokens)

let parse_line line =
  match String.split_on_char ' ' (String.trim line) with
  | "acc" :: "=" :: e1 :: e2 :: e3 :: rest ->
      { expr = parse_expr [ e1; e2; e3 ]; cond = parse_cond rest }
  | _ -> failwith ("Invalid line: " ^ line)

(* form to lambda *)

let form_to_lambda ({ expr; cond } : stmt) =
  let condf a =
    match cond with Always -> true | Lt z -> a < z | Gt z -> a > z
  in
  let exprf a = match expr with Add z -> z + a | SubFrom z -> z - a in
  fun a -> if condf a then exprf a else a

let reduce seed fs = List.fold_left (fun acc f -> f acc) seed fs

(* test *)

let test =
  [
    "acc = acc + 48 if acc < 460";
    "acc = 1538 - acc";
    "acc = 2109 - acc if acc > 1055";
    "acc = acc + 513";
    "acc = acc + -8 if acc > 1554";
    "acc = 3937 - acc";
    "acc = 4773 - acc if acc > 2385";
    "acc = acc + 1 if acc > 2380";
    "acc = 4765 - acc if acc < 2382";
    "acc = acc + -1 if acc < 2384";
    "acc = 4769 - acc if acc < 2385";
    "acc = acc + -359";
  ]

let test1 () =
  let t1 =
    test |> List.map parse_line |> List.map form_to_lambda |> reduce 2026
  in
  assert (t1 = 3545)

let p1 filename =
  filename |> Common.slurp_lines |> List.map parse_line
  |> List.map form_to_lambda |> reduce 2026

(* part two *)

let test2 =
  [
    412;
    415;
    416;
    421;
    422;
    423;
    424;
    429;
    430;
    433;
    438;
    441;
    442;
    447;
    448;
    449;
    450;
    455;
    456;
    459;
    460;
    463;
    464;
    469;
    470;
    471;
    472;
    477;
    478;
    481;
    486;
    489;
    490;
    495;
    496;
    497;
    498;
    503;
    504;
    507;
  ]
