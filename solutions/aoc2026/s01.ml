open Utils
open Syntax
include Solution.Default

let solve rev =
  Iter.(
    In.lines ()
    |> map int_of_string
    |> fold (fun tbl i -> tbl.%{i} <- 1 + (tbl.%?{i} or 0);tbl) ~%[]
    |> items
    |> sort ~compare:(Cmp.snd ~rev) (* fold (fun l a -> List.insert_sorted ~topk:3 (Cmp.snd ~rev) a l)*)
    |> take 3                       (* list *)
    |> map fst
    |> prod int
    |> Solution.result "%d")
let solve_part1 () = solve true
let solve_part2 () = solve false
