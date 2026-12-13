open Utils
include Solution.Default

(*            012345 *)
let colors = "roygbv"
let color = String.index colors
let read_input () =
  Iter.In.line () |> String.map (fun c -> Char.chr (color c))
let ncols = String.length colors
let jump l l' =
  let d = (l' - l) mod ncols in
  d + ncols * int_of_bool (d <= 0)

let simple_jump _ c _ = c
let long_jump s =
  let table = Array.make ncols 0 in
  String.iter (fun c -> let l = Char.code c in
                table.(l) <- table.(l) + 1) s;
  let cols = Iter.(iarray table |> filter (fun (_,n) -> n <> 0)) in 
  (fun _ l ->
     let l', n = Iter.max_ ~compare:(fun (l1, _) (l2, _) -> 
         compare (jump l l1) (jump l l2)) cols
     in
     table.(l') <- n - 1;
     l')
let solve prepare =
  let s = read_input () in
  let next = prepare s in
  let _, n = s |> String.fold_left (fun (l, pos) c ->
      let l' = next (Char.code c) l in
      l', (pos + (jump l l'))) (0,0)
  in
  Solution.result "%d" n

let solve_part1 () = solve simple_jump
let solve_part2 () = solve long_jump