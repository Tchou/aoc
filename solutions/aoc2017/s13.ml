open Utils
include Solution.Default

let read_input () =
  Iter.In.scan "%d: %d" (fun a b -> (a,b))

  (*
    S is at the top a times (len -1)*2k  
  *)

let calc_severity l =
  Iter.fold (fun acc (a,b) ->
      if a mod ((b-1)*2) = 0 then acc + a * b else acc
    ) 0 l

let solve_part1 () =
  let l = read_input () in
  let n = calc_severity l in
  Solution.result "%d" n


let sieve l =
  let rec loop i =
    if List.for_all (fun (a, b) ->
        (i + a) mod ((b-1)*2) <> 0) l
    then i 
    else loop (i + 1)
  in
  loop 0

let solve_part2 () =
  let l = read_input () |> Iter.to_list in
  let n = sieve l in
  Solution.result "%d" n

