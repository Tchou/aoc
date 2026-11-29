open Utils
open Syntax
include Solution.Default

let read_input () = Iter.In.fields ' '

let count_valid tr l =
  Iter.(
    l
    |> count_if (fun l -> 
        let memo = ~%[] in
        List.for_all (fun s -> 
            let s = tr s in
            let b = memo %? s in
            memo.%{s} <- ();
            not b) l
      ))
let solve tr =
  let l = read_input () in
  let n = count_valid tr l in
  Solution.result "%d" n

let solve_part1 () = solve Fun.id

let sort_string s =
  String.explode s |> List.sort (Char.compare) |> String.implode
let solve_part2 () = solve sort_string
