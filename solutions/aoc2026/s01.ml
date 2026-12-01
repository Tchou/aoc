open Utils
open Syntax
include Solution.Default

let solve rev =
  Iter.(
    In.lines ()
    |> map int_of_string
    |> fold (fun tbl i -> tbl.%{i} <- 1 + (tbl.%?{i} or 0);tbl) ~%[]
    |> items 
    |> sort ~compare:(Cmp.snd ~rev)
    |> take 3
    |> map fst
    |> prod int
    |> Solution.result "%d")
let solve_part1 () = solve true
let solve_part2 () = solve false
