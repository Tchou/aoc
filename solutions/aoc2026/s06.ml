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

For that grid size we would be finished, but if we continue:
6 = { 1, 5, 8, 9 } remaining candidates are { 1, 8 } (cause 5 and 9 are taken)

  ... 6 - 1
      |   |
      8 - Y
Y has to be :  { 3, 4, 6 } ∩ { 3, 6, 8 } \ 6 = { 3 }

For part 1, we could fix the corner and walk down the diagonal until we reach the middle
(we can choose any corner). The more general solution is the propagate function below.
It starts from an initial grid and propagates constraints. Whenever a single coordinate
is completely specified we fill it. We iterate until no more cell is added. 
For part one we then retrieve the number in the middle. 
For part two we iterate try all four corners (twice each for the choice of right/below)
as the top-left corner. We just need to test whether the grid has the 1,2,3 points
int the correct position and translate the coordinates for 2026.
*)

type t = {
  grid : IG.t;
  marked : (int, (int*int)) Hashtbl.t;
  tbl : (int, ISet.t) Hashtbl.t;
}
let inter_opt o1 o2 =
  match o1, o2 with
    None, None -> None
  | Some _, None -> o1
  | None, Some _ -> o2
  | Some s1, Some s2 -> Some (ISet.inter s1 s2)

let mark t pos n =
  assert (not (t.marked %? n));
  t.grid.IG.!(pos) <- n;
  t.marked.%{n} <- pos

let get t p =
  if p = 0 then None
  else
    let set = t.tbl.%{p} in
    Some (ISet.filter (fun i -> not (Hashtbl.mem t.marked i)) set)

let propagate ?(stop=(fun _ -> false)) t =
  let rec loop n_marked =
    IG.iter (fun pos p ->
        if p = 0 then begin
          let res = ref None in
          IG.iter4 (fun _ n _ ->
              res := inter_opt !res (get t n)
            ) t.grid pos;
          match !res with
          | Some s when ISet.is_singleton s ->
            let v = ISet.choose s in
            mark t pos v
          | _ -> ()
        end ) t.grid;
    let n_marked' = Hashtbl.length t.marked in 
    if n_marked' <> n_marked && not (stop t) then loop n_marked'
  in
  loop (Hashtbl.length t.marked)

let grid_size tbl =
  Hashtbl.length tbl |> float |> sqrt |> int_of_float
let mk tbl =
  let len = grid_size tbl in
  let grid = IG.make len len 0 in
  { tbl; grid; marked = ~%[] }

let find_center tbl =
  let mid = grid_size tbl / 2 in
  Iter.(tbl |> items |> find_map (fun (c, s) ->
      match ISet.to_list s with
        [r; b] ->
        let t = mk tbl in
        mark t (0,0) c; mark t (1,0) r; mark t (0,1) b;
        propagate ~stop:(fun t -> t.grid.IG.!(mid, mid) <> 0) t;
        Some (t.grid.IG.!(mid, mid))
      | _ -> None
    ) |> Option.get)

let solve_part1 () =
  let tbl = read_input () in
  let n = find_center tbl in
  Solution.result "%d" n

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
     p2 +! d_2_3 = p3  then
    let offset = orig_p1 -! p1 in
    Some (t.marked.%{target} +! offset)
  else None

let find_target tbl =
  let stop t = t.marked %? 1 && t.marked %? 2 && t.marked %? 3 && t.marked %? target in
  Iter.(tbl |> items |> find_map (fun (c, s) ->
      match ISet.to_list s with
        [r; b] -> 
        [(r,b);(b,r)] |> List.find_map (fun (r, b) ->
            let t = mk tbl in
            mark t (0,0) c; mark t (1,0) r; mark t (0,1) b;
            propagate ~stop t;
            check_valid t)
      | _ -> None
    ) |> Option.get)

let solve_part2 () =
  let tbl = read_input () in
  let x, y = find_target tbl in
  Solution.result "%d,%d" x y


