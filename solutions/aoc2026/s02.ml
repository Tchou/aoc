open Utils
include Solution.Default

(*           012345*)
let colors = "roygbv"
let ncols = String.length colors
let jump l l' =
  let d = (l' - l) mod ncols in
  if d = 0 then ncols
  else if d < 0 then d + ncols
  else d

let make_simple_jump s =
  let i = ref 0 in
  (fun () -> !i >= String.length s),
  (fun l -> 
     let l' = String.index colors s.[!i] in
     let d = jump l l' in
     incr i ;
     l', d)

let make_long_jump s =
  let table = Array.make ncols 0 in
  String.iter (fun c -> let l = String.index colors c in
                table.(l) <- table.(l) + 1) s;
  (fun () -> Array.for_all ((=) 0) table),
  (fun l ->
     let l_max = ref 0 in
     let d_max = ref 0 in
     for i = 0 to ncols - 1 do
       if table.(i) > 0 then
         let d = jump l i in
         if d > !d_max then (d_max := d; l_max := i)
     done;
     table.(!l_max) <- table.(!l_max) - 1;
     !l_max, !d_max)


let rec run stop next l pos =
  if stop () then
    pos
  else
    let l', d = next l in
    run stop next l' (pos + d)

let solve mk_jump =
  let s = Iter.In.line () in
  let stop, next = mk_jump s in
  let n = run stop next 0 0 in
  Solution.result "%d" n

let solve_part1 () = solve make_simple_jump
let solve_part2 () = solve make_long_jump