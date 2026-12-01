open Utils
include Solution.Default
let read_input () =
  Iter.(In.lscan "%d %d" |> fold (fun (acc1, acc2) A.[i1; i2] ->
      (i1::acc1, i2::acc2)
    ) ([], []))

let mk_sol f =
  let l1, l2 = read_input () in
  let res = f l1 l2 in
  Solution.result "%d" res

let solve_part1 () =
  mk_sol (fun l1 l2 ->
      List.fold_left2 (fun acc i1 i2 ->
          acc + (abs (i1 - i2)))
        0
        (List.sort compare l1)
        (List.sort compare l2))

let solve_part2 () =
  mk_sol (fun l1 l2 ->
      let open Syntax in
      let count = ~%[] in
      l2 |> List.iter (fun i2 ->
          count.%{i2}<- 1+ (count.%?{i2} or 0));
      l1 |> List.map(fun i -> i * (count.%?{i} or 0))
      |> Iter.list 
      |> Iter.(sum int)
    )
