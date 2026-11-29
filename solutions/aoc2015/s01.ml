open Utils
include Solution.Default

let count s = 
  Iter.(string s
        |> fold (fun acc c -> if c = '('  then acc+1 else acc-1) 0)

let find_basement_step s =
  let floor = ref 0 in
  Iter.(istring s
        |> find (fun (i, c) -> 
            if c = '(' then incr floor else decr floor;
            !floor = -1
          ))
  |> fst |> succ
let solve_part1 () =
  let s = Iter.In.line () in
  let n = count s in 
  Solution.result "%d" n

let solve_part2 () =
  let s = Iter.In.line () in
  let n = find_basement_step s in 
  Solution.result "%d" n

