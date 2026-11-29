open Utils
open Syntax
include Solution.Default

let read_input () =
  Iter.In.scan "%d" Fun.id

let solve_part1 () =
  let l = read_input () in
  let n = Iter.(sum int l) in
  Solution.result "%d" n

let repeat numbers =
  let cache = ~%[] in
  let rec loop l acc =
    match l with
      [] -> loop numbers acc
    | n :: ll ->
      let nacc = n + acc in
      if cache %? nacc then nacc else begin
        cache.%{nacc} <- ();
        loop ll nacc
      end
  in
  loop numbers 0


let solve_part2 () =
  let l = read_input () |> Iter.to_list in
  let n = repeat l in
  Solution.result "%d" n


