open Utils
include Solution.Default

let read_input ()  =
  Input2.lscan "%dx%dx%d" (fun x -> `L x)

let paper (l, w, h) =
  let a1 = l * w in 
  let a2 = l * h in 
  let a3 = w * h in
  let s = min a1 (min a2 a3) in 
  s + 2 * (a1 + a2 + a3)


let ribbon (l, w, h) = 
  let perim = 2 * (l + w + h - (max l (max w h))) in
  let bow = l * w * h in
  bow + perim

let solve f () =
  Input2.lscan' "%dx%dx%d"
  |> Iter.fold (fun acc (`Line Format.Args.(x::y::z::_)) -> acc + f (x,y,z)) 0
  |> Solution.result "%d"
let solve_part1 = solve paper
let solve_part2 = solve ribbon
