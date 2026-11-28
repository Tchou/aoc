open Utils
open Syntax


include Solution.Default

let most_frequent compare pos l =
  let h = ~%[] in
  Iter.(l 
        |> list
        |> iter (fun s ->
            let c = s.[pos] in
            h.%{c} <- 1 + (h.%?{c} or 0)
          );
        h |> items |> max_ ~compare) 
  |> fst

let compare_max a b = compare (snd a) (snd b)
let compare_min a b = - compare_max a b
let word comp l =
  let b = Buffer.create 16 in
  for i = 0 to String.length (List.hd l) - 1 do
    Buffer.add_char b (most_frequent comp i l);
  done;
  Buffer.contents b

let read_input () = Input2.lines () |> Iter.to_list

let solve comp =
  let l = read_input () in
  let w = word comp l in
  Solution.result "%s" w

let solve_part1 () = solve compare_max
let solve_part2 () = solve compare_min
