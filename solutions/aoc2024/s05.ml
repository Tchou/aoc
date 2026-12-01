open Utils
open Syntax
include Solution.Default
let read_input () =
  let order = ~%[] in
  Iter.(In.lscan ~stop:String.is_empty "%d|%d"
        |> iter (fun A.[a; b] ->order.%{a,b}<-()));
  let updates =
    Iter.(In.fields ',' |> map (List.map int_of_string) |> to_list)
  in
  order, updates

let is_sorted order update =
  let rec loop l =
    match l with
    | [] | [ _ ] -> Some (update)
    | u1 :: (u2 :: _ as l) ->
      if order %? (u1, u2) then loop l 
      else None
  in
  loop update

let sort_ord order update =
  match is_sorted order update with
    Some _ -> None
  | None ->
    let compare x y =
      if x = y then 0
      else if order %? (x, y) then -1 else 1
    in
    Some (List.sort compare update)

let sum order sort updates =
  Iter.(updates
        |> list
        |> map (fun l ->
            match sort_ord order l with
              Some l -> List.nth l (List.length l /2)
            | None -> 0)
        |> sum int)

let solve sort =
  let order, updates = read_input () in
  let n = sum order sort updates in
  Solution.result "%d" n

let solve_part1 () = solve is_sorted
let solve_part2 () = solve sort_ord
