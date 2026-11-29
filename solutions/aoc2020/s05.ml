open Utils
include Solution.Default

let parse_binary =
  String.fold_left (fun acc c ->
      let b = match c with 'R'|'B' -> 1 | _ -> 0 in
      (acc lsl 1) lor b) 0
let load_input f =
  Iter.In.lines () |> Iter.map f
let solve_part1 () =
  Iter.(load_input parse_binary
        |> max_)
  |> Solution.result "%d"
let solve_part2 () =
  let arr = Array.make 1024 false in
  Iter.In.lines () 
  |> Iter.iter (fun s -> arr.(parse_binary s) <- true);
  Iter.(
    range int ~start:1 (Array.length arr - 2)
    |> find (fun i ->
        arr.(i-1) && arr.(i+1) && not arr.(i)
      ))
  |>
  Solution.result "%d" 

