open Utils
include Solution.Default

type op =
    App of int
  | Mul of int
  | Div of int
  | Subst of string * string
  | Oct
  | Bksp

let (let*%) o f = match o with None -> f () | Some v -> v
let parse_op s =
  let so x = Scanf.sscanf_opt s x in
  let*% () = so "[%d]" (fun x -> App x) in
  let*% () = so "[*%d]" (fun x -> Mul x) in
  let*% () = so "[/%d]" (fun x -> Div x) in
  let*% () = so "[%[0-9]->%[0-9]]" (fun s1 s2 -> Subst (s1, s2)) in 
  let*% () = so "[oct]" Oct in
  let*% () = so "[bksp]" Bksp in
  failwith ("Invalid operator "^ s)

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
  let tbl = Array.make 10000 false in
  let todo = Queue.create () in
  Queue.add (0, 1) todo;
  tbl.(0) <- true;
  let acc = ref 0 in
  while not (Queue.is_empty todo) do
    let s, d = Queue.take todo in
    ops |> List.iter (fun op ->
        let v = apply_op op s in
        if v < 10000 && not tbl.(v) then begin
          acc := !acc + v;
          tbl.(v) <- true;
          if d < depth then Queue.add (v, d+1) todo;
        end);
  done;
  !acc

let solve f =
  let ops = read_input () in
  let n = f ops in 
  Solution.result "%d" n

let solve_part1 () = solve (saturate 3)
let solve_part2 () = solve (saturate max_int)