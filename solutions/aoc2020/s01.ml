open Utils
open Syntax

include Solution.Default

let load_input () =
  Iter.In.lines ()
  |> Iter.map int_of_string |> Iter.to_list

let find2020 l =
  let cache = ~%[] in
  let rec loop l =
    match l with
      [] -> assert false
    | i :: ll ->
      let j = 2020 - i in
      if cache %? j then i * j
      else if cache %? i then i * j
      else (cache.%{i}<- (); cache.%{j}<-(); loop ll)
  in
  loop l

let solve_part1 () =
  load_input ()
  |> find2020
  |> Solution.result "%d"
let solve_part2 () =
  let numbers = load_input () in
  let cache = ~%[] in
  let () =
    List.iteri (fun i n ->
        List.iteri (fun j m ->
            if j > i then cache.%{(n+m)} <- (n,m);
          ) numbers) numbers
  in
  List.find (fun k ->
      let c = 2020 - k in
      match cache.%?{c} with
        Some (n,m) -> Solution.result "%d" (k*n*m); true
      | None -> false
    ) numbers
  |> ignore
