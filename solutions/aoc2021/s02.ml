open Utils

include Solution.Default

let solve_part1 () =
  let x, y =
    Iter.In.scan "%s %d"  (fun s d -> (s,d))
    |> Iter.fold (fun (hpos, depth) (s, d) ->
        match s with
          "forward" -> (hpos + d, depth)
        | "down" -> (hpos, depth + d)
        | "up" -> (hpos, depth - d)
        | _ -> assert false
      ) (0, 0)
  in Solution.result "%d" (x*y)
let solve_part2 () =
  let x, y, _ =
    Input.fold_scan "%s %d" (fun (hpos, depth, aim) s d ->
        match s with
          "forward" -> (hpos + d, depth + aim * d, aim)
        | "down" -> (hpos, depth, aim + d)
        | "up" -> (hpos, depth, aim - d)
        | _ -> assert false
      ) (0, 0, 0)
  in Solution.result "%d" (x*y)

