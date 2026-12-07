open Utils
open Syntax
include Solution.Default

type loc = 
    At of (Q.t * Q.t)
  | Rel of (Q.t * Q.t) * string
  | Mid of string * string

let parse_loc s =
  let so x = Scanf.sscanf_opt s x in
  let*% () = so "%[A-Z] is at %d,%d" (fun s x y -> s, At Q.(of_int x, of_int y)) in
  let*% () = so "%[A-Z] is %d,%d from %[A-Z]" (fun s x y d -> s, Rel (Q.(of_int x, of_int y), d)) in
  let*% () = so "%[A-Z] is between %[A-Z] and %[A-Z]" (fun s a b ->s, Mid(a, b)) in
  failwith ("Invalid location " ^ s)


let read_input () =
  let tbl = ~%[] in
  Iter.(In.lines () |> 
        map parse_loc
        |> iter (fun (s, loc) ->
            tbl.%{s} <- loc :: (tbl.%?{s} or [])));
  tbl

let (+~) (x1, y1) (x2, y2) =
  Q.(x1 + x2, y1 +  y2)
let (-~) (x1, y1) (x2, y2) =
  Q.(x1 - x2, y1 -  y2)
let ( *~) k (x, y) =
  Q.(k * x, k* y)
let (/~)  (x, y) k =
  Q.(x /k, y / k)

let rec solve tbl cache id =
  match cache.%?{id} with
    Some _ as r -> r
  | None ->
    let*& p = solve_list tbl cache id (tbl.%?{id} or []) in
    cache.%{id} <- p; Some p
and solve_list tbl cache id =
  function 
    [] -> None
  | loc :: locs ->
    let r = 
      match loc with
        At pos -> Some pos
      | Rel (pos, d) -> 
        let*& pos' = solve tbl cache d in 
        Some (pos +~ pos')
      | Mid (a, b) ->
        let*& p1 = solve tbl cache a in
        let*& p2 = solve tbl cache b in
        Some (p1 +~ ((p2 -~ p1 )/~ (Q.of_int 2)))
    in
    match r with
      None -> solve_list tbl cache id locs
    | Some _ -> r

let solve_part1 () =
  let tbl = read_input () in
  let x, y = solve tbl ~%[] "SHOVEL" |> Option.get in
  Solution.result "%a,%a" Q.pp_print x Q.pp_print y 
