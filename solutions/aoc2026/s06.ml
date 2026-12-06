open Utils
open Syntax
include Solution.Default
module IG = Grid.IntGrid
module ISet = Set.Make(Int)

let read_input () =
  let tbl = ~%[] in
  Iter.(In.lscan "%d-%s"
        |> iter (fun A.[a;s]->
            s |> String.split_on_char ','
            |> List.map int_of_string
            |> List.iter (fun b ->
                tbl.%{a} <- ISet.(add b (tbl.%?{a} or empty));
                tbl.%{b} <- ISet.(add a (tbl.%?{b} or empty));
              )
          ));
  tbl

(*
Example expands to:
1 -> {3, 4, 6}
2 -> {5, 9}
3 -> {1, 8}
4 -> {1, 9}
5 -> {2, 6, 7}
6 -> {1, 5, 8, 9}
7 -> {5, 8}
8 -> {3, 6, 7}
9 -> {2, 4, 6}

Likewise for our input, once expanded each number has exactly 2, 3 or 4 neighbours.
Only 4 nodes have 2 neighbours, these are the 4 corners.

2 - 5           or 2 - 9
|   |               |  |
9 - X               5 -X
Whatever choice we make we have the constraint that
X ∈ ({ 2, 6, 7 } ∩ { 2, 4, 6 }) \ 2 = { 6 }

For part 1, we could fix the corner and walk down the diagonal until we reach the middle
(we can choose any corner). The more general solution is the propagate function below.
It starts from an initial grid and propagates constraints. Whenever a single coordinate
is completely specified we mark it. When we mark a coordinate, we add its unmarked neighbours
to a todo list. We continue as long as there is work to do or a stop condition is reached.
For part 1, the stop condition is to have (mid, mid) marked.
For part 2, the stop condition is to have 1, 2, 3, and 2026 marked. Then, going by the
given example, we only need to apply a simple translation to our grid coordinates.
 - Check that 1, 2, 3 are relatively positionned as in the instructions
 - Compute the difference between the original 1 (the one from the instructions) and ours
 and apply this shift to our position for 2026.
 We could be even faster for part 2 by computing only one grid, and finding which of the 8
 transformation needs to be applied to the coordinates.
*)

type t = {
  grid : IG.t;
  marked : (int, (int * int)) Hashtbl.t;
  tbl : (int, ISet.t) Hashtbl.t;
  todo : (int * int) Stack.t; (* unmarked neihgbours of nodes that have just been marked *)
}

let grid_size tbl =
  Hashtbl.length tbl |> float |> sqrt |> int_of_float

let mk tbl =
  let len = grid_size tbl in
  let grid = IG.make len len 0 in
  { tbl; grid; marked = ~%[]; todo = Stack.create () }

let mark t pos n =
  t.grid.IG.!(pos) <- n;
  t.marked.%{n} <- pos;
  IG.iter4 (fun pos p _ -> if p = 0 then Stack.push pos t.todo) t.grid pos

let propagate ~stop t =
  while not (Stack.is_empty t.todo || stop t) do
    let pos = Stack.pop t.todo in
    let res = ref None in
    IG.iter4 (fun _ n _ ->
        res := Option.blend ISet.inter !res t.tbl.%?{n}
      ) t.grid pos;
    !res
    |> Option.map (ISet.filter (fun i -> not (t.marked %? i)))
    |> Option.iter (fun s -> if ISet.is_singleton s then
                       let v = ISet.choose s in
                       mark t pos v)
  done

let filter_map_corners tbl f =
  Iter.(tbl |> items |> find_map (fun (c, s) ->
      match ISet.to_list s with
        [r; b] -> f tbl c r b
      | _ -> None))
  |> Option.get

let find_center tbl c r b =
  let t = mk tbl in
  let mid = IG.width t.grid / 2 in
  mark t (0,0) c; mark t (1,0) r; mark t (0,1) b;
  propagate ~stop:(fun t -> t.grid.IG.!(mid, mid) <> 0) t;
  Some (t.grid.IG.!(mid, mid))

let orig_p1 = 47,30 and orig_p2 = 29,59 and orig_p3 = 56,35
let target = 2026
let d_1_2 = Grid.(orig_p2 -! orig_p1)
let d_1_3 = Grid.(orig_p3 -! orig_p1)
let d_2_3 = Grid.(orig_p3 -! orig_p2)

let check_valid t =
  let open Grid in
  let p1 = t.marked.%{1} in
  let p2 = t.marked.%{2} in
  let p3 = t.marked.%{3} in
  if p1 +! d_1_2 = p2 &&
     p1 +! d_1_3 = p3 &&
     p2 +! d_2_3 = p3 then
    let offset = orig_p1 -! p1 in
    Some (t.marked.%{target} +! offset)
  else None

let find_target tbl c r b =
  let stop t = t.marked %? 1 && t.marked %? 2 && t.marked %? 3 && t.marked %? target in
  [(r,b);(b,r)] |> List.find_map (fun (r, b) ->
      let t = mk tbl in
      mark t (0,0) c; mark t (1,0) r; mark t (0,1) b;
      propagate ~stop t;
      check_valid t)

let solve find pp =
  let tbl = read_input () in
  let r = filter_map_corners tbl find in
  Solution.result "%a" pp r

let solve_part1 () =
  solve find_center Format.pp_print_int
let solve_part2 () =
  solve find_target (fun fmt (x, y) -> Ansi.fprintf fmt "%d,%d" x y)

