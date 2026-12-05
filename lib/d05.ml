module ISet = Set.Make (Int)

type instruction =
  | Number of int
  | Multiply of int
  | Divide of int
  | Replace of int * int
  | Octal
  | Backspace

(** NOTE: Replace the placeholder instructions below with the actual buttons. *)
let buttons : instruction list = [ (**** Instruction; Instruction; ... ****) ]

(* helper to replace digit a with digit b *)
let replace n a b =
  let ns = string_of_int n in
  let a = string_of_int a in
  let b = string_of_int b in
  let rec loop s =
    if String.length s < String.length a then s
    else if String.sub s 0 (String.length a) = a then
      b
      ^ loop
          (String.sub s (String.length a) (String.length s - String.length a))
    else String.sub s 0 1 ^ loop (String.sub s 1 (String.length s - 1))
  in
  int_of_string (loop ns)

let p1_apply n instruction =
  match instruction with
  | Number x -> (n * 10) + x
  | Multiply x -> n * x
  | Divide x -> n / x
  | Replace (a, b) -> replace n a b
  | Octal -> int_of_string (Printf.sprintf "%o" n)
  | Backspace -> n / 10

(* apply each button to one value and collect the results list *)
let apply_buttons_to_value apply_f value buttons =
  List.map (apply_f value) buttons

(* apply each button to each value in the set 
   and collect the unique results (a set) *)
let apply_buttons_to_set apply_f buttons value_set =
  ISet.fold
    (fun value results ->
      List.fold_left
        (fun results result -> ISet.add result results)
        results
        (apply_buttons_to_value apply_f value buttons))
    value_set ISet.empty

(* Partial function definition of the last for brevity.
   Takes the last result set and advances it 
   by applying all buttons to each value in the set *)
let step apply_f = apply_buttons_to_set apply_f buttons

(** PART ONE: apply buttons three times to the singleton 0, then sum **)

let p1 () =
  let values =
    List.fold_left
      (fun values _ -> step p1_apply values)
      (ISet.singleton 0) [ 1; 2; 3 ]
  in
  ISet.fold ( + ) values 0

(** PART TWO has an overflow protection **)

let p2_apply n instruction =
  let res = p1_apply n instruction in
  if res > 9999 then n else res

let p2 () =
  let rec loop set_acc last_cardinality =
    let set_acc = step p2_apply set_acc in
    let cardinality = ISet.cardinal set_acc in
    if cardinality = last_cardinality then set_acc else loop set_acc cardinality
  in
  let reachable_values = loop (ISet.singleton 0) 0 in
  ISet.fold ( + ) reachable_values 0
