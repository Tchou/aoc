open Utils
include Solution.Default

let read_input () =
  Input2.read_line ()

let digit c = Char.code c - Char.code '0'

let count s o =
  let total = ref 0 in
  let len = String.length s in
  String.iteri (fun i c -> 
      if c = s.[(i+o) mod len] then
        total := !total + digit c) s;
  !total
let solve s o =
  let n = count s o in
  Solution.result "%d" n

let solve_part1 () =
  let s = read_input () in
  solve s 1

let solve_part2 () =
  let s = read_input () in
  solve s (String.length s / 2)
