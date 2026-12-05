open Utils
open Syntax
include Solution.Default

type op =
    App of int
  | Mul of int
  | Div of int
  | Subst of string * string
  | Oct
  | Bksp

let parse_op s =
  let so x = Scanf.sscanf_opt s x in
  let*% () = so "[%d]" (fun x -> App x) in
  let*% () = so "[*%d]" (fun x -> Mul x) in
  let*% () = so "[/%d]" (fun x -> Div x) in
  let*% () = so "[%[0-9]->%[0-9]]" (fun s1 s2 -> Subst (s1, s2)) in 
  let*% () = so "[oct]" Oct in
  let*% () = so "[bksp]" Bksp in
  failwith (Printf.sprintf "Invalid operator %s" s)

let read_input () =
  Iter.In.line () 
  |> String.split_on_char ' '
  |> List.map parse_op

let apply_op op s =
  match op with
    App d -> s * 10 + d
  | Mul n -> s * n
  | Div n -> s / n
  | Subst (sub, by) -> 
    String.replace_all ~sub ~by (string_of_int s)
    |> int_of_string
  | Oct -> Printf.sprintf "%o" s |> int_of_string
  | Bksp -> if s < 10 then 0 else s / 10

let saturate depth ops =
  let tbl = ~%[0, false] in
  let iops = Iter.list ops in
  let acc = ref 0 in
  let rec loop d =
    let n = !acc in
    let args = Iter.(items tbl |> to_list) in
    (* extract all keys to update while we iterate *)
    let () =
      let@ (s, seen) = Iter.list args in
      if not seen then begin
        let@ op = iops in
        let v = apply_op op s in
        if v <= 9999 && not (tbl %? v) then
          (acc := !acc + v; Hashtbl.add tbl v false);
        tbl.%{s} <- true
      end
    in
    if n <> !acc && d < depth then loop (d+1)
  in
  loop 1;
  !acc

let solve f =
  let ops = read_input () in
  let n = f ops in 
  Solution.result "%d" n

let solve_part1 () = solve (saturate 3)
let solve_part2 () = solve (saturate max_int)