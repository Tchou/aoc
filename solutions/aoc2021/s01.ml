open Utils

include Solution.Default

let solve_part1 () =
  Iter.(In.lscan "%d" 
        |> fold (fun (count, prev) A.[d] ->
            (if d > prev then count+1 else count), d) (0, max_int)
        |> fst)
  |> Solution.result "%d"

let solve_part2 () =
  let a0 = Iter.In.line () |> int_of_string in
  let a1 = Iter.In.line () |> int_of_string in
  let a2 = Iter.In.line () |> int_of_string in
  let window = [|a0; a1; a2|] in
  let s = a0 + a1 + a2 in
  Iter.(In.lscan "%d" 
        |> fold (fun (count, sum) A.[d] ->
            let nsum = sum - window.(0) + d in
            let count = if nsum > sum then count + 1 else count in
            window.(0) <- window.(1);
            window.(1) <- window.(2);
            window.(2) <- d;
            (count, nsum)) (0, s))
  |> fst
  |> Solution.result "%d"

